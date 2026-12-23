"""Every figure of the R package: its description, its pixels from the engine, and its drawing with matplotlib"""
import json

import numpy as np
import pytest
from conftest import REFERENCE, SMALL, THREADS

import bartmachine
from bartmachine import plots

OPTIONS = {name: value for name, value in SMALL.items() if name != "num_trees"}


@pytest.fixture(scope="module")
def model(data):
    return bartmachine.bart_machine(*data, **SMALL)


@pytest.fixture(scope="module")
def classifier(data):
    X, y = data
    return bartmachine.bart_machine(X, y > y.mean(), **SMALL)


@pytest.fixture(scope="module")
def figures(data, model, classifier):
    """Every figure, by name, with its number of panels"""
    X, y = data
    importance = bartmachine.investigate_var_importance(X, y, num_replicates=3, num_trees=5, **OPTIONS)
    pairs = bartmachine.interaction_investigator(X, y, num_replicates=3, num_trees=5, **OPTIONS)
    rmses = bartmachine.rmse_by_num_trees(X, y, [2, 5, 10], num_replicates=2, **OPTIONS)
    test = bartmachine.cov_importance_test(X, y, "x1", num_permutations=9, **SMALL)
    chosen = bartmachine.var_selection_by_permute(X, y, num_replicates=2, num_permutations=20, num_trees=5, num_threads=THREADS,
                                          options={"num_burn_in": 20, "num_samples": 40, "num_chains": 2, "seed": 3})
    return {
        "normality of the errors": (model.check_assumption_error_normality().figure, 1),
        "variance of the errors": (model.check_assumption_homoskedasticity(X, tests="white").figure, 1),
        "variance of the errors against y": (model.check_assumption_homoskedasticity(X, tests="white", hetero_plot="ys").figure, 1),
        "convergence": (plots.plot_convergence_diagnostics(model), 4),
        "convergence of a classification": (plots.plot_convergence_diagnostics(classifier), 3),
        "one convergence plot": (plots.plot_convergence_diagnostics(model, ["tree_depths"]), 1),
        "y against its fit": (plots.plot_y_vs_yhat(model, X, y), 1),
        "credible intervals": (plots.plot_y_vs_yhat(model, X, y, intervals="credible"), 1),
        "prediction intervals": (plots.plot_y_vs_yhat(model, X, y, intervals="prediction", conf_level=0.9, in_sample=False), 1),
        "sigma^2": (plots.sigsqs_histogram(model), 1),
        "sigma": (plots.sigsqs_histogram(model, sigma=True, conf_level=0.5), 1),
        "partial dependence": (model.pd_plot(X, "x1", np.unique(np.quantile(X[:, 0], plots.PD_QUANTILES))).figure, 1),
        "partial dependence of a classification": (classifier.pd_plot(X, 0, [0.2, 0.5, 0.8]).figure, 1),
        "importance": (importance.figure(), 1),
        "interactions": (pairs.figure(num_var_plot=3), 1),
        "rmse by number of trees": (rmses.figure(), 1),
        "permutation test": (test.figure(), 1),
        "variable selection": (chosen.figure(), 2),
    }


def test_engine_reduce_is_plain_double_arithmetic_in_index_order(data):
    """The engine's sums and means, with which the package averages what R averages, so that the bits are R's"""
    from bartmachine import _core

    x = np.array([[1.0, np.nan], [np.nan, np.nan], [2.0, np.nan]])  # 3 x 2, the second column all NaN
    means = _core.reduce(x, False, True, True)
    assert means.shape == (2,) and means[0] == 1.5 and np.isnan(means[1])
    assert np.isnan(_core.reduce(x, False, True, False)[0])
    assert _core.reduce(x, True, False, True).tolist() == [1.0, 0.0, 2.0]
    assert _core.reduce(np.array([[0.1, 0.2, 0.3], [1.0, 2.0, 3.0]]), True, False, False).tolist() == [0.1 + 0.2 + 0.3, 6.0]
    assert _core.reduce(np.array([[0.1, 0.2, 0.3], [1.0, 2.0, 3.0]]).T, False, False, False).tolist() == [0.1 + 0.2 + 0.3, 6.0]  # any layout
    assert _core.reduce([1e16, 1.0, -1e16, 1.0], False, False, False).tolist() == [1.0]  # not compensated, not pairwise
    X, y = data
    importance = bartmachine.investigate_var_importance(X, y, num_replicates=3, num_trees=5, **OPTIONS)
    assert list(importance.mean.values()) == _core.reduce(importance.proportions, False, True, False).tolist()


def test_results_behind_the_plots(data, model):
    X, y = data
    importance = bartmachine.investigate_var_importance(X, y, num_replicates=3, num_trees=5, **OPTIONS)
    assert importance.features == ["x1", "x2", "x3"] and importance.proportions.shape == (3, 3)
    np.testing.assert_allclose(importance.proportions.sum(axis=1), 1)
    assert max(importance.mean, key=importance.mean.get) == "x1" and all(s >= 0 for s in importance.sd.values())
    by_trees = bartmachine.investigate_var_importance(X, y, num_replicates=3, num_trees=5, type="trees", **OPTIONS)
    assert not np.array_equal(by_trees.proportions, importance.proportions)
    pairs = bartmachine.interaction_investigator(X, y, num_replicates=3, num_trees=5, **OPTIONS)
    assert pairs.mean.shape == pairs.sd.shape == (3, 3) and np.isnan(pairs.mean[2, 0]) and pairs.mean[0, 0] >= 0
    rmses = bartmachine.rmse_by_num_trees(X, y, [2, 10], num_replicates=2, **OPTIONS)
    assert rmses.rmses.shape == (2, 2) and rmses.rmses[:, 1].mean() < rmses.rmses[:, 0].mean()
    assert np.array_equal(rmses.rmses, bartmachine.rmse_by_num_trees(X, y, [2, 10], num_replicates=2, **OPTIONS).rmses)
    assert not np.array_equal(rmses.rmses, bartmachine.rmse_by_num_trees(X, y, [2, 10], num_replicates=2, in_sample=True, **OPTIONS).rmses)
    assert model.tree_depths().shape == model.tree_num_nodes().shape == (40, 10)
    assert (model.tree_num_nodes() >= 2 * model.tree_depths() + 1).all() and model.tree_num_nodes().min() >= 1
    assert (model.num_iterations, model.num_chains, model.num_burn_in, model.thin) == (40, 2, 20, 1)
    record = model.sigsq_record()
    assert record.shape == (41, 2)
    # the draw that is kept with the trees of an iteration is the one they were drawn with: that of the iteration before
    assert np.array_equal(record[20:40, 0], model.get_sigsqs()[:20]) and np.array_equal(record[20:40, 1], model.get_sigsqs()[20:])
    acceptance = model.acceptance_record()
    assert acceptance.shape == (41, 2) and (acceptance[0] == 0).all() and 0 <= acceptance.min() <= acceptance.max() <= 1
    with pytest.raises(ValueError, match="at least 2"):
        bartmachine.investigate_var_importance(X, y, num_replicates=1)


def test_selection_cutoffs(data):
    X, y = data
    chosen = bartmachine.var_selection_by_permute(X, y, num_replicates=2, num_permutations=20, num_trees=5, num_threads=THREADS,
                                          options={"num_burn_in": 20, "num_samples": 40, "num_chains": 2, "seed": 3})
    share = chosen.inclusion_proportions
    assert set(chosen.local) == {f for f in share if share[f] > chosen.local_cutoffs[f]}
    assert set(chosen.global_max) == {f for f in share if share[f] > chosen.global_max_cutoff}
    assert set(chosen.global_se) == {f for f in share if share[f] > chosen.global_se_cutoffs[f]}


def test_descriptions_and_pixels(figures):
    for name, (figure, panels) in figures.items():
        description = figure.description
        assert sum(len(part["panels"]) for part in description) == panels, name
        assert json.loads(figure.to_json()) == description
        for part in description:
            for panel in part["panels"]:
                assert panel["layers"] and panel["theme"] in ("gray", "minimal") and (panel["title"] or panel["y_label"]), name
        pixels = figure.pixels(300, 200)
        assert pixels.shape == (200, 300, 4) and pixels.dtype == np.uint8 and len(np.unique(pixels.reshape(-1, 4), axis=0)) > 2, name
        png = figure.png(300, 200)
        assert png[:8] == b"\x89PNG\r\n\x1a\n" and figure._repr_png_()[:8] == png[:8], name
    one = figures["sigma^2"][0]
    assert one.pixels(300, 200, scale=2).shape == (200, 300, 4) and not np.array_equal(one.pixels(300, 200, scale=2), one.pixels(300, 200))


def test_png_files_hold_the_pixels(figures, tmp_path):
    import struct
    import zlib

    for name, (w, h) in {"sigma^2": (121, 81), "convergence": (240, 160)}.items():  # one part, and several side by side
        figure = figures[name][0]
        figure.save(tmp_path / "figure.png", w, h)
        file = (tmp_path / "figure.png").read_bytes()
        width, height, depth, color = struct.unpack(">IIBB", file[16:26])
        assert (width, height, depth, color) == (w, h, 8, 6)
        data, at = b"", 8
        while at < len(file):
            (size,), kind = struct.unpack(">I", file[at : at + 4]), file[at + 4 : at + 8]
            assert zlib.crc32(file[at + 4 : at + 8 + size]) == struct.unpack(">I", file[at + 8 + size : at + 12 + size])[0]
            data += file[at + 8 : at + 8 + size] if kind == b"IDAT" else b""
            at += 12 + size
        rows = np.frombuffer(zlib.decompress(data), dtype=np.uint8).reshape(h, 1 + w * 4)
        assert (rows[:, 0] == 0).all() and np.array_equal(rows[:, 1:].reshape(h, w, 4), figure.pixels(w, h))
    with pytest.raises(ValueError, match="pixels"):
        figures["sigma^2"][0].pixels(10, 10)


def test_matplotlib_draws_every_figure(figures):
    matplotlib = pytest.importorskip("matplotlib")
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    for name, (figure, panels) in figures.items():
        drawn = figure.draw()
        axes = drawn.get_axes()
        assert len(axes) == panels, name
        described = [panel for part in figure.description for panel in part["panels"]]
        for ax, panel in zip(axes, described):
            assert ax.get_title(loc="left").split("\n")[0] == panel["title"].split("\n")[0], name
            assert ax.get_xlabel() == panel["x_label"] and ax.get_ylabel() == panel["y_label"], name
            assert ax.lines or ax.collections or ax.patches, name
            if panel["categories"]:
                assert [t.get_text() for t in ax.get_xticklabels()] == panel["categories"], name
            if panel["legend"]:
                assert [t.get_text() for t in ax.get_legend().get_texts()] == [e["label"] for e in panel["legend"]["entries"]], name
        drawn.canvas.draw()
        plt.close(drawn)
    figure, ax = plt.subplots()
    assert figures["sigma^2"][0].draw(ax) is figure
    with pytest.raises(ValueError, match="2 panels"):
        figures["variable selection"][0].draw(ax)
    plt.close(figure)


def test_methods_draw_with_matplotlib(data, model):
    matplotlib = pytest.importorskip("matplotlib")
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    X, y = data
    drawn = [
        model.plot_convergence_diagnostics(),
        model.plot_y_vs_yhat(X, y, intervals="credible"),
        model.plot_sigsqs_histogram(),
        bartmachine.cov_importance_test(X, y, num_permutations=5, **SMALL).plot(),
        bartmachine.investigate_var_importance(X, y, num_replicates=2, num_trees=5, **OPTIONS).plot(),
        bartmachine.interaction_investigator(X, y, num_replicates=2, num_trees=5, **OPTIONS).plot(),
        bartmachine.rmse_by_num_trees(X, y, [2, 5], num_replicates=2, **OPTIONS).plot(),
    ]
    assert [len(figure.get_axes()) for figure in drawn] == [4, 1, 1, 1, 1, 1, 1]
    for figure in drawn:
        plt.close(figure)


def test_pd_plot_gives_the_values_and_draws(data, model, monkeypatch):
    plt = pytest.importorskip("matplotlib.pyplot")
    X, _ = data
    plt.close("all")
    got = model.pd_plot(X, "x1", [0.2, 0.8], conf_level=0.9)
    assert len(plt.get_fignums()) == 1 and got.values.tolist() == [0.2, 0.8] and got.averages.shape == (2, 40)
    assert got.figure.description[0]["panels"][0]["layers"] and got.figure.png(300, 200)
    figure, ax = plt.subplots()
    model.pd_plot(X, 0, [0.2, 0.8], ax=ax)
    assert len(plt.get_fignums()) == 2 and ax.lines
    plt.close("all")
    without = model.pd_plot(X, "x1", [0.2, 0.8], plot=False)
    assert without.figure is None and not plt.get_fignums() and np.array_equal(without.averages, got.averages)
    monkeypatch.setitem(__import__("sys").modules, "matplotlib.pyplot", None)  # as if it were not installed
    with pytest.warns(UserWarning, match="matplotlib is not installed") as said:
        assert model.pd_plot(X, "x1", [0.2, 0.8]).figure.png(300, 200)
    assert said[0].filename == __file__


def test_what_cannot_be_plotted(data, model, classifier):
    X, y = data
    loaded = bartmachine.from_bytes(model.to_bytes())
    assert loaded.num_iterations == 0 and loaded.sigsq_record().size == 0 and loaded.acceptance_record().size == 0
    with pytest.raises(ValueError):
        plots.plot_convergence_diagnostics(loaded)
    assert plots.sigsqs_histogram(loaded).png(100, 100)  # the draws are in the file
    for call in (classifier.check_assumption_error_normality, lambda: plots.plot_y_vs_yhat(classifier, X, y), lambda: plots.sigsqs_histogram(classifier)):
        with pytest.raises(ValueError, match="regression"):
            call()
    with pytest.raises(ValueError, match="no plot"):
        plots.plot_convergence_diagnostics(model, ["trees"])
    with pytest.raises(ValueError, match="no sigma"):
        plots.plot_convergence_diagnostics(classifier, ["sigsqs"])
    with pytest.raises(ValueError, match="intervals must be"):
        plots.plot_y_vs_yhat(model, X, y, intervals="both")


# ---- bartMachine(print_tree_illustrations = TRUE): files in the working directory

def reference_sizes(name):
    """The sizes of the pictures of a model in bindings/reference/illustrations, which are those of R's files"""
    rows = [row.split("\t") for row in (REFERENCE / "illustrations" / "layouts.txt").read_text().splitlines()]
    return [(int(r[3]), int(r[4])) for r in rows if r[:2] == ["size", name]]


def written(folder):
    return sorted(p.name for p in folder.iterdir())


def test_tree_illustrations(regression, tmp_path, monkeypatch, capsys):
    from matplotlib.image import imread

    monkeypatch.chdir(tmp_path)
    options = dict(num_trees=3, num_burn_in=50, num_samples=4, num_chains=1, seed=5)
    plain = bartmachine.bart_machine(regression.X, regression.y, **options)
    assert written(tmp_path) == []
    drawn = bartmachine.bart_machine(regression.X, regression.y, print_tree_illustrations=True, verbose=True, **options)
    assert capsys.readouterr().out.endswith("printing the illustrations of the trees of 4 posterior samples, which is slow...\n")
    assert drawn.to_bytes() == plain.to_bytes()
    names = [f"BART_sample_{g:05d}.png" for g in range(1, 5)]
    assert written(tmp_path) == names
    sizes = reference_sizes("small")
    assert len(sizes) == 4
    for name, (width, height) in zip(names, sizes):
        assert imread(tmp_path / name).shape[:2] == (height, width)


def test_tree_illustrations_of_other_models(data, tmp_path, monkeypatch):
    X, y = data
    monkeypatch.chdir(tmp_path)
    options = dict(num_burn_in=5, num_samples=2, num_chains=1, seed=1)
    for fit in (lambda: bartmachine.bart_machine(X, y, num_trees=2, heteroskedastic=True, print_tree_illustrations=True, **options),
                lambda: bartmachine.bart_machine_ordinal(X, np.digitize(y, np.quantile(y, [0.3, 0.6])), [0, 1, 2], num_trees=2, print_tree_illustrations=True, **options),
                lambda: bartmachine.bart_machine_cv(X, y, num_trees_cvs=[2], k_cvs=[2], k_folds=2, print_tree_illustrations=True, **options),
                lambda: bartmachine.bart_machine_cv(X, np.digitize(y, np.quantile(y, [0.3, 0.6])), levels=[0, 1, 2], num_trees_cvs=[2], k_cvs=[2], k_folds=2,
                                                    print_tree_illustrations=True, **options)):
        fit()
        assert written(tmp_path) == ["BART_sample_00001.png", "BART_sample_00002.png"]
        for file in tmp_path.iterdir():
            file.unlink()
    for fit in (bartmachine.bart_machine, bartmachine.bart_machine_cv):
        with pytest.raises(ValueError, match="not available"):
            fit(X, np.digitize(y, np.quantile(y, [0.3, 0.6])).astype(str), print_tree_illustrations=True, **options)
    with pytest.raises(TypeError, match="print_tree_illustrations"):
        bartmachine.bart_machine_hurdle(X, np.abs(y), print_tree_illustrations=True)
    assert written(tmp_path) == []


def test_tree_illustrations_of_the_logarithm(regression, tmp_path, monkeypatch, capsys):
    y = regression.y - regression.y.min() + 1
    monkeypatch.chdir(tmp_path)
    from matplotlib.image import imread

    drawn = bartmachine.bart_machine(regression.X, y, num_trees=3, num_burn_in=50, num_samples=4, num_chains=1, seed=5, response_transform="log",
                                     print_tree_illustrations=True)
    assert isinstance(drawn, bartmachine.ExtendedModel)
    sizes = reference_sizes("small_log")
    assert len(sizes) == 4
    assert written(tmp_path) == [f"BART_sample_{g:05d}.png" for g in range(1, 5)]
    assert [imread(tmp_path / name).shape[1::-1] for name in written(tmp_path)] == sizes
    for file in tmp_path.iterdir():
        file.unlink()
    capsys.readouterr()
    fit = bartmachine.bart_machine_cv(regression.X, y, num_trees_cvs=[2], k_cvs=[2], k_folds=2, num_burn_in=5, num_samples=2, num_chains=1, seed=1,
                                      response_transform="log", print_tree_illustrations=True, verbose=True)
    assert isinstance(fit.model, bartmachine.ExtendedModel)
    assert capsys.readouterr().out.count("printing the illustrations of the trees of 2 posterior samples") == 1
    assert written(tmp_path) == ["BART_sample_00001.png", "BART_sample_00002.png"]
