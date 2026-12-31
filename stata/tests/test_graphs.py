"""The translation of the figures into Stata's graph commands. The commands are checked as texts: no Stata drew them (../TESTED.md)."""
import re

import pytest

import host
from conftest import SMALL, THREADS

REFIT = f"threads({THREADS}) nolog"
PLOT_TYPES = ("scatter", "line", "function", "pcspike", "bar", "rcap", "rarea", "connected")


def layer(kind, **fields):
    base = {
        "type": kind, "x": [], "y": [], "x_end": [], "y_end": [], "intercept": 0, "slope": 1, "color": "#000000", "colors": [], "fill": "#595959",
        "outline": False, "shape": "circle", "shapes": [], "size": 0.5, "alpha": 1, "dashed": False, "bar_width": 0.9,
    }
    base.update(fields)
    return base


def panel(layers, **fields):
    base = {
        "title": "", "subtitle": "", "x_label": "x", "y_label": "y", "theme": "gray", "x_limits": [None, None], "y_limits": [None, None],
        "categories": [], "layers": layers, "legend": None,
    }
    base.update(fields)
    return base


def plots_of(command):
    """The plots of a twoway command: the texts between its top-level parentheses, before the comma of its options."""
    assert command.startswith("twoway (")
    out, depth, start, quoted = [], 0, None, False
    for i, c in enumerate(command):
        if c == '"':
            quoted = not quoted
        elif quoted:
            continue
        elif c == "(":
            if depth == 0:
                start = i
            depth += 1
        elif c == ")":
            depth -= 1
            if depth == 0:
                out.append(command[start + 1 : i])
        elif c == "," and depth == 0:
            return out, command[i + 1 :]
    raise AssertionError("a twoway command without options")


def check(data, commands, panels, name="bartmachine"):
    """What must hold of every figure: the commands are well formed and name only variables that exist, of equal lengths."""
    lengths = {len(values) for values in data.values()}
    assert len(lengths) == 1 and lengths.pop() >= 1
    for variable in data:
        assert re.fullmatch(r"p\d+_[a-z0-9_]+", variable) and len(variable) <= 32
    twoways = [c for c in commands if c.startswith("twoway ")]
    combines = [c for c in commands if c.startswith("graph combine ")]
    assert len(twoways) == panels and len(twoways) + len(combines) == len(commands)
    assert len(combines) == (1 if panels > 1 else 0)
    used = set()
    for command in commands:
        assert "`" not in command and "$" not in command and "\n" not in command
        assert command.count('"') % 2 == 0
        bare = re.sub(r'"[^"]*"', '""', command)
        assert bare.count("(") == bare.count(")")
        for color in re.findall(r'color\(([^)]*)\)', command):
            if color == "white":
                continue
            match = re.fullmatch(r'"(\d+) (\d+) (\d+)(%\d+)?"', color)
            assert match, color
            assert all(0 <= int(v) <= 255 for v in match.groups()[:3])
            assert match.group(4) is None or 0 <= int(match.group(4)[1:]) < 100
    for command in twoways:
        plots, options = plots_of(command)
        for plot in plots:
            kind = plot.split()[0]
            assert kind in PLOT_TYPES, plot
            if kind == "function":
                assert re.match(r"function y = \(-?[0-9.e+-]+\) \+ \(-?[0-9.e+-]+\)\*x, range\(-?[0-9.e+-]+ -?[0-9.e+-]+\) ", plot), plot
                continue
            variables = plot.split(",")[0].split()[1:]
            assert len(variables) == {"scatter": 2, "line": 2, "connected": 2, "bar": 2, "rcap": 3, "rarea": 3, "pcspike": 4}[kind]
            for variable in variables:
                assert variable in data, (variable, plot)
            used.update(variables)
        assert re.search(r"\bname\(\w+, replace\)", options)
        assert ("nodraw" in options) == (panels > 1)
        assert "legend(" in options and "xtitle(" in options and "ytitle(" in options
        for order in re.findall(r"legend\(order\(((?:\d+ \"[^\"]*\" ?)+)\)", options):
            for key in re.findall(r"(\d+) \"", order):
                assert 1 <= int(key) <= len(plots)
    assert used == set(data)
    last = commands[-1]
    assert re.search(rf"\bname\({name}, replace\)", last)
    if combines:
        names = re.match(r"graph combine ([\w ]+),", combines[0]).group(1).split()
        assert names == [f"{name}_{i}" for i in range(1, panels + 1)]
        for i, command in enumerate(twoways, 1):
            assert f"name({name}_{i}, replace)" in command


# ---- The translator, on descriptions written here


def test_every_layer_type():
    description = [
        {
            "panels": [
                panel(
                    [
                        layer("ribbon", x=[1, 2, 3], y=[0, 0, 0], y_end=[1, 2, 1], fill="#DEDEDE", alpha=0.5),
                        layer("bars", x=[1, 2, 3], y=[3, 1, 2], bar_width=0.5, fill="#B3B3B3", color="#FFFFFF", outline=True),
                        layer("errorbars", x=[1, 2, 3], y=[2.5, 0.5, 1.5], y_end=[3.5, 1.5, 2.5], bar_width=0.2, color="#966363", size=0.6),
                        layer("segments", x=[1, 2], y=[0, 0], x_end=[1, 2], y_end=[2, None], color="#228B22"),
                        layer("line", x=[1, 2, None, 3], y=[1, 2, None, 1], color="#0000FF", dashed=True, size=1.2),
                        layer("points", x=[1, 2, 3, None], y=[1, 2, 1, 5], color="#FF0000", shape="open_circle", size=3, alpha=0.4),
                        layer("hlines", y=[0.5, 1.5], color="#006400"),
                        layer("vlines", x=[2], color="#BEBEBE", dashed=True),
                        layer("abline", intercept=-0.5, slope=1e-05, color="#000000", dashed=True),
                    ],
                    title='A "title"\nof two lines', subtitle="with `macro' and $global", x_label="x\nsecond line", y_limits=[0, 4], x_limits=[None, 5],
                )
            ]
        }
    ]
    data, commands = host.graph_commands(description, "g1")
    check(data, commands, 1, "g1")
    command = commands[0]
    plots, options = plots_of(command)
    assert [p.split()[0] for p in plots] == ["rarea", "bar", "rcap", "pcspike", "line", "scatter", "function"]
    assert plots[0] == 'rarea p1_l1_y p1_l1_y2 p1_l1_x, fcolor("222 222 222%50") lwidth(none)'
    assert plots[1] == 'bar p1_l2_y p1_l2_x, barwidth(0.5) fcolor("179 179 179") lcolor("255 255 255") lwidth(medium)'
    assert plots[2] == 'rcap p1_l3_y p1_l3_y2 p1_l3_x, lcolor("150 99 99") lwidth(medium)'
    assert plots[3] == 'pcspike p1_l4_y p1_l4_x p1_l4_y2 p1_l4_x2, lcolor("34 139 34") lwidth(medium)'
    assert plots[4] == 'line p1_l5_y p1_l5_x, lcolor("0 0 255") lpattern(dash) lwidth(thick) cmissing(n)'
    assert plots[5] == 'scatter p1_l6_y p1_l6_x, msymbol(Oh) mcolor("255 0 0%40") msize(medium)'
    assert plots[6] == 'function y = (-0.5) + (1e-05)*x, range(0.75 5) lcolor("0 0 0") lpattern(dash) lwidth(medium)'
    assert data["p1_l6_x"][:3] == [1.0, 2.0, 3.0] and data["p1_l6_x"][3] is None  # the point without x is skipped
    assert data["p1_l4_y2"][:2] == [2.0, 4.0]  # a segment without an end goes to the top of the panel
    assert data["p1_l5_x"] == [1.0, 2.0, None, 3.0]
    assert 'yline(0.5 1.5, lcolor("0 100 0") lpattern(solid) lwidth(medium))' in options
    assert 'xline(2, lcolor("190 190 190") lpattern(dash) lwidth(medium))' in options
    assert """title("A 'title'" "of two lines", position(11) size(medsmall))""" in options
    assert """subtitle("with 'macro' and global", position(11) size(small))""" in options
    assert 'xtitle("x" "second line")' in options and 'ytitle("y")' in options
    assert "yscale(range(-0.2 4.2))" in options and "xscale(range(5))" in options
    assert 'plotregion(fcolor("235 235 235"))' in options and "legend(off)" in options and "name(g1, replace)" in options


def test_points_by_color_and_shape_with_a_legend():
    legend = {"title": "In Interval", "lines": False, "entries": [{"label": "TRUE", "color": "#00008B", "shape": "circle"}, {"label": "FALSE", "color": "#FF0000", "shape": "cross"}]}
    points = layer(
        "points", x=[1, 2, 3, 4], y=[1, 2, 3, 4], colors=["#00008B", "#FF0000", "#00008B", "#FF0000"], shapes=["circle", "cross", "circle", "star"]
    )
    data, commands = host.graph_commands([{"panels": [panel([points], legend=legend, theme="minimal")]}])
    check(data, commands, 1)
    plots, options = plots_of(commands[0])
    assert plots[:3] == [
        'scatter p1_l1g1_y p1_l1g1_x, msymbol(O) mcolor("0 0 139") msize(vsmall)',
        'scatter p1_l1g2_y p1_l1g2_x, msymbol(X) mcolor("255 0 0") msize(vsmall)',
        'scatter p1_l1g3_y p1_l1g3_x, msymbol(+) mcolor("255 0 0") msize(vsmall)',
    ]
    assert data["p1_l1g1_x"][:2] == [1.0, 3.0] and data["p1_l1g1_x"][2:] == [None] * (len(data["p1_l1g1_x"]) - 2)
    # the keys of the legend are plots of their own, without points
    assert plots[3:] == ['scatter p1_na p1_na, msymbol(O) mcolor("0 0 139")', 'scatter p1_na p1_na, msymbol(X) mcolor("255 0 0")']
    assert all(v is None for v in data["p1_na"])
    assert 'legend(order(4 "TRUE" 5 "FALSE") title("In Interval", size(small)) position(3) cols(1))' in options
    assert "plotregion" not in options


def test_categories_lines_in_the_legend_and_like_lines_as_one_plot():
    legend = {"title": "", "lines": True, "entries": [{"label": "1", "color": "#1B9E77", "shape": "circle"}]}
    lines = [layer("line", x=[1, 2], y=[j, j + 1], color="#B3B3B3", alpha=0.4) for j in range(30)]
    lines.append(layer("line", x=[1, 2], y=[5, 5], color="#0000FF", size=1))
    lines.append(layer("line", x=[1, 2], y=[6, 6], color="#B3B3B3", alpha=0.4))
    data, commands = host.graph_commands([{"panels": [panel(lines, legend=legend, categories=["a x b", 'b "x" c', "c"])]}])
    check(data, commands, 1)
    plots, options = plots_of(commands[0])
    assert [p.split()[0] for p in plots] == ["line", "line", "line", "connected"]
    assert len(data["p1_l1_x"]) == 30 * 2 + 29 and data["p1_l1_x"][:5] == [1.0, 2.0, None, 1.0, 2.0]
    assert """xlabel(1 "a x b" 2 "b 'x' c" 3 "c", angle(90))""" in options and "xscale(range(0.4 3.6))" in options
    assert 'legend(order(4 "1") position(3) cols(1))' in options
    assert plots[3] == 'connected p1_na p1_na, msymbol(O) mcolor("27 158 119") lcolor("27 158 119")'


def test_a_line_is_cut_at_the_limits_of_the_axis():
    """As ggplot2's coord_cartesian() does; Stata would widen the axis. The limits with their 5%: -0.5 to 10.5"""
    line = layer("line", x=[0, 1, 2, 3, 4, 5], y=[21.5, -0.5, 5, 16, 5, None])
    data, commands = host.graph_commands([{"panels": [panel([line], y_limits=[0, 10])]}])
    check(data, commands, 1)
    assert data["p1_l1_x"] == [0.5, 1, 2, 2.5, None, 3.5, 4, None] and data["p1_l1_y"] == [10.5, -0.5, 5, 10.5, None, 10.5, 5, None]
    data, _ = host.graph_commands([{"panels": [panel([line])]}])
    assert data["p1_l1_y"] == [21.5, -0.5, 5, 16, 5, None]


def test_several_panels_and_parts_are_combined():
    one = {"panels": [panel([layer("hlines", y=[1])])]}
    two = {"panels": [panel([layer("points", x=[1], y=[1])]), panel([layer("points", x=[1, 2], y=[1, 2])])]}
    data, commands = host.graph_commands([one, one, one], "conv", columns=2)
    check(data, commands, 3, "conv")
    assert commands[-1] == "graph combine conv_1 conv_2 conv_3, cols(2) graphregion(fcolor(white)) name(conv, replace)"
    assert plots_of(commands[0])[0] == ["scatter p1_none p1_none"]  # twoway needs a plot
    data, commands = host.graph_commands([two], columns=2)
    check(data, commands, 2)
    assert "cols(1)" in commands[-1]  # the panels of a part are one above the other
    assert data["p1_l1_x"] == [1.0, None]


def test_what_the_translator_refuses():
    with pytest.raises(host.StataError, match="does not know the layer"):
        host.graph_commands([{"panels": [panel([layer("violin")])]}])
    with pytest.raises(host.StataError, match="does not know the shape"):
        host.graph_commands([{"panels": [panel([layer("points", x=[1], y=[1], shape="square")])]}])
    with pytest.raises(host.StataError, match="not a color"):
        host.graph_commands([{"panels": [panel([layer("line", x=[1], y=[1], color="red")])]}])
    with pytest.raises(host.StataError, match="not a valid name"):
        host.graph_commands([{"panels": [panel([])]}], "my graph")


# ---- Every graph of the package, from models


def test_graphs_of_a_regression(regression):
    stata = regression
    before = dict(stata.state.variables)

    result = stata.draw("plot_convergence")
    assert result.rc == 0, result.error
    check(result.data, result.commands, 4)
    assert "cols(2)" in result.commands[-1]
    assert "Sigsq Estimates over MCMC Iteration" in result.commands[0] and "Percent Acceptance" in result.commands[1]
    assert 'legend(order(' in result.commands[1] and 'title("Chain"' in result.commands[1]
    assert len(plots_of(result.commands[2])[0]) < 10  # the lines of the trees are one plot
    result = stata.draw("plot_convergence", "plots(tree_depths) name(depths)")
    check(result.data, result.commands, 1, "depths")

    result = stata.draw_check("error_normality", f"threads({THREADS})")
    check(result.data, result.commands, 1)
    assert "Assessment of Normality" in result.commands[0] and "shapiro-wilk" in result.commands[0] and "(function y = " in result.commands[0]
    tests = stata.matrix("m_tests")
    assert stata.draw_check("error_normality", "noplot").commands == [] and stata.matrix("m_tests") == tests
    small = f"tests(white) threads({THREADS}) nolog"
    axes = []
    for options in ("", "hetero_plot(ys)", "residuals(out_of_fold) k_folds(3) seed(1)", "name(variance)"):
        result = stata.draw_check("homoskedasticity", f"{small} {options}")
        assert result.rc == 0, result.error
        check(result.data, result.commands, 1, *(["variance"] if "name" in options else []))
        assert "yline(0," in result.commands[0]
        axes.append(result.data)
        tests = stata.matrix("m_tests")
        assert stata.draw_check("homoskedasticity", f"{small} {options} noplot").commands == [] and stata.matrix("m_tests") == tests
    assert axes[0] == axes[3] and axes[0] != axes[1] and axes[0] != axes[2]
    # the residuals that are drawn are those that were tested, also out of fold, as in R
    for options in ("", "residuals(out_of_fold) k_folds(3) seed(1)", "hetero_plot(ys) residuals(out_of_fold) k_folds(3) seed(1)"):
        result = stata.draw_check("homoskedasticity", f"{small} {options} generate(tested)")
        tested, y = stata.state.variables.pop("tested"), stata.column("y")
        against = y if "ys" in options else [a - b for a, b in zip(y, tested)]
        drawn = [(result.data[name], result.data[name.replace("_y", "_x")]) for name in result.data if name.endswith("_y")]
        assert any([v for v in ys if v is not None] == list(tested) and [v for v in xs if v is not None] == against for ys, xs in drawn), options
    assert stata.draw("errors").rc == 198  # the combined graph is gone

    for intervals, text in (("", "Fitted vs. Actual"), ("intervals(credible)", "Cred. Int."), ("intervals(prediction) level(90) outofsample", "90% Pred. Int.")):
        result = stata.draw("plot_y_vs_yhat", f"{intervals} threads({THREADS})")
        assert result.rc == 0, result.error
        check(result.data, result.commands, 1)
        assert text in result.commands[0]
        assert ("pcspike" in result.commands[0]) == bool(intervals)
    assert "Out-of-Sample" in result.commands[0] or "Out-Of-Sample" in result.commands[0]

    result = stata.draw("sigsqs")
    check(result.data, result.commands, 1)
    assert "(bar " in result.commands[0] and "Histogram of Sigma^2s" in result.commands[0] and "xline(" in result.commands[0]
    result = stata.draw("sigsqs", "plot_sigma level(80)")
    check(result.data, result.commands, 1)
    assert "80% Credible Interval" in result.commands[0]

    # the graphs of results need the result
    for kind in ("investigate_var_importance", "interaction_investigator", "rmse_by_num_trees", "cov_importance_test", "var_selection_by_permute"):
        result = stata.draw(kind)
        assert result.rc == 198 and f"run {kind}" in result.error
    for old in ("sigsq", "importance", "interactions", "rmse", "permtest", "select"):  # the kinds have the names of R's functions
        assert "there is no graph" in stata.draw(old).error

    result = stata.draw_pd("a", f"threads({THREADS})")
    check(result.data, result.commands, 1)
    assert "(rarea " in result.commands[0] and "Partial Dependence Plot" in result.commands[0]
    values = stata.matrix("m_pd")[0]
    assert result.data["p1_l1_x"][: len(values)] == [v[0] for v in values]
    assert stata.draw_pd("a", f"noplot threads({THREADS})").commands == [] and stata.matrix("m_pd")[0] == values
    check(*(lambda r: (r.data, r.commands))(stata.draw_pd("a", f"name(a_curve) threads({THREADS})")), 1, "a_curve")

    stata.ok("importance", model="bartmachine", options=f"num_replicates(2) num_trees(5) {REFIT}")
    result = stata.draw("investigate_var_importance", "num_var_plot(3)")
    check(result.data, result.commands, 1)
    assert "(bar " in result.commands[0] and "(rcap " in result.commands[0] and "angle(90)" in result.commands[0]
    assert len(re.search(r"xlabel\((.*?), angle", result.commands[0]).group(1).split('" ')) == 3

    stata.ok("interactions", model="bartmachine", options=f"num_replicates(2) num_trees(5) {REFIT}")
    result = stata.draw("interaction_investigator")
    check(result.data, result.commands, 1)
    assert "Relative Importance" in result.commands[0] and '"a x b"' in result.commands[0]

    stata.ok("rmse", model="bartmachine", options=f"num_trees(5 10) num_replicates(2) {REFIT}")
    result = stata.draw("rmse_by_num_trees")
    check(result.data, result.commands, 1)
    assert "RMSE by Number of Trees" in result.commands[0]

    stata.ok("permtest", vars="a", model="bartmachine", options=f"num_permutations(5) {REFIT}")
    result = stata.draw("cov_importance_test")
    check(result.data, result.commands, 1)
    assert "pval = 0.167" in result.commands[0]

    stata.ok("select", model="bartmachine", options=f"num_replicates(2) num_permutations(19) num_trees(5) {REFIT}")
    result = stata.draw("var_selection_by_permute", "name(sel)")
    check(result.data, result.commands, 2, "sel")
    assert "Local Procedure" in result.commands[0] and "Simul. Max and SE Procedures" in result.commands[1]
    assert result.commands[2].startswith("graph combine sel_1 sel_2, cols(1)")
    assert "plotregion" not in result.commands[0]  # theme minimal

    # the user's data are as they were
    assert stata.state.variables == before

    # errors
    assert stata.draw("nosuch").rc == 198
    assert stata.draw("sigsqs", "plots(sigsqs)").rc == 198
    assert stata.draw("plot_convergence", "plots(nosuch)").rc == 198
    assert stata.draw("plot_y_vs_yhat", "intervals(both)").rc == 198
    for kind, options in (("homoskedasticity", "hetero_plot(x)"), ("error_normality", "hetero_plot(ys)"), ("independence", "order(a) noplot"), ("independence", "order(a) name(g)"),
                          ("error_normality", "name(1x)")):
        assert stata.draw_check(kind, options).rc == 198, (kind, options)
    assert stata.draw("sigsqs", "name(1x)").rc == 198
    assert stata.call("graph_data").rc == 198  # nothing is pending after an error


def test_graphs_of_a_classification(classification):
    stata = classification
    result = stata.draw("plot_convergence")
    assert result.rc == 0, result.error
    check(result.data, result.commands, 3)  # no sigma^2
    for result in (stata.draw("plot_y_vs_yhat"), stata.draw("sigsqs"), stata.draw_check("error_normality"), stata.draw_check("homoskedasticity")):
        assert result.rc == 198 and "regression" in result.error
    result = stata.draw_pd("a", f"threads({THREADS})")
    check(result.data, result.commands, 1)
    stata.ok("permtest", vars="", model="bartmachine", options=f"num_permutations(4) {REFIT}")
    result = stata.draw("cov_importance_test")
    check(result.data, result.commands, 1)


def test_graph_leaves_out_what_cannot_be_drawn(regression):
    from conftest import small_data

    data = small_data()
    data["a"][0] = None
    data["y"][1] = None
    regression.set_data(data)
    result = regression.draw("plot_y_vs_yhat", f"threads({THREADS})")
    assert result.rc == 0, result.error
    check(result.data, result.commands, 1)
    assert sum(v is not None for v in result.data["p1_l1_x"]) == 68
