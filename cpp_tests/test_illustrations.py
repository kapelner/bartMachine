"""bartMachine(print_tree_illustrations = TRUE) through the C interface, against bindings/reference/illustrations (what R draws, make_illustrations_reference.R), with
nothing but ctypes: python3 test_illustrations.py <library> <bindings/reference> [<directory>]. The place and the label of every node and the size of every picture
are R's; the files have R's names and decode as PNG with the pixels that they should have. <directory>: keeps some of the pictures there, to look at."""
import csv
import json
import tempfile
import zlib

from c_interface import *

want, sizes = {}, {}
for row in (reference / "illustrations" / "layouts.txt").read_text().splitlines():
    what, model, sample, *rest = row.split("\t")
    if what == "size":
        sizes[model, int(sample)] = tuple(int(v) for v in rest)
    else:
        tree, x, depth, left, label = rest
        want.setdefault((model, int(sample)), {}).setdefault(int(tree), []).append((float(x), int(depth), int(left), label))


def decoded(png):
    """(width, height, rows of RGB bytes) of a PNG file without row filters; checks its chunks"""
    assert png[:8] == b"\x89PNG\r\n\x1a\n"
    at, parts = 8, []
    while at < len(png):
        size = int.from_bytes(png[at:at + 4], "big")
        body = png[at + 4:at + 8 + size]
        assert int.from_bytes(png[at + 8 + size:at + 12 + size], "big") == zlib.crc32(body), "a checksum"
        parts.append((body[:4], body[4:]))
        at += 12 + size
    assert [name for name, _ in parts] == [b"IHDR", b"PLTE", b"IDAT", b"IEND"]
    header = parts[0][1]
    width, height = int.from_bytes(header[:4], "big"), int.from_bytes(header[4:8], "big")
    assert header[8:] == bytes([8, 3, 0, 0, 0])
    palette, raw, row = parts[1][1], zlib.decompress(parts[2][1]), width + 1
    assert len(raw) == row * height and all(raw[row * i] == 0 for i in range(height))
    channels = [bytes(palette[c::3]) for c in range(3)]
    rows = []
    for i in range(height):
        line, rgb = raw[row * i + 1:row * (i + 1)], bytearray(3 * width)
        for c in range(3):
            rgb[c::3] = line.translate(channels[c])
        rows.append(bytes(rgb))
    return width, height, rows


def picture(model, sample):
    size = c.c_size_t()
    check(lib.bart_tree_illustration(model, sample - 1, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(lib.bart_tree_illustration(model, sample - 1, buffer, c.byref(size)))
    return buffer.raw


def compare(name, model):
    samples = [s for n, s in sizes if n == name]
    assert samples, name
    for sample in samples:
        layout = json.loads(text_of(lib.bart_tree_layout_json, model, sample - 1))
        assert (layout["width"], layout["height"]) == sizes[name, sample], (name, sample)
        got = {m + 1: list(zip(t["x"], t["depth"], t["left"], t["label"])) for m, t in enumerate(layout["trees"])}
        assert got == want[name, sample], (name, sample, [(a, b) for m in got for a, b in zip(got[m], want[name, sample][m]) if a != b][:3])
        width, height, rows = decoded(picture(model, sample))
        assert (width, height) == sizes[name, sample]
        # the lines are where the layout says: the pixel right of a split node at its height is dark, and that between two levels of a daughter
        leaves = [max(x for x, *_ in tree) + 1 for tree in got.values()]
        unit, start = width / sum(leaves), 0
        for tree, wide in zip(got.values(), leaves):
            for x, depth, left, label in tree:
                if left >= 0:
                    at, y = int((start + x) * unit), 90 * (depth + 1)
                    assert min(rows[y][3 * at], rows[y - 1][3 * at]) < 160, (name, sample, label)
                    for daughter in (left, left + 1):
                        at = int((start + tree[daughter][0]) * unit)
                        assert min(rows[y + 45][3 * k] for k in (at - 1, at, at + 1)) < 160, (name, sample, label)
                else:  # the value of a leaf is blue
                    at, y = int((start + x) * unit), 90 * (depth + 1) + 7
                    near = [rows[j][3 * i:3 * i + 3] for j in range(y - 6, y + 7) for i in range(max(0, at - 12), min(width, at + 12))]
                    assert any(p[2] > p[0] + 100 for p in near), (name, sample, label)
            start += wide


def files(model, name):
    with tempfile.TemporaryDirectory() as folder:
        shares = []
        report = Progress(lambda share, user: shares.append(share) or 0)
        check(lib.bart_print_tree_illustrations(model, folder.encode(), report, None))
        num = lib.bart_num_samples(model)
        found = sorted(p.name for p in Path(folder).iterdir())
        assert found == [f"BART_sample_{g:05d}.png" for g in range(1, num + 1)], found
        assert shares == [g / num for g in range(1, num + 1)]
        for g in range(1, num + 1):
            assert (Path(folder) / found[g - 1]).read_bytes() == picture(model, g)
        # the progress function stops it after a file
        stop = Progress(lambda share, user: 1)
        for p in Path(folder).iterdir():
            p.unlink()
        assert lib.bart_print_tree_illustrations(model, folder.encode(), stop, None) == 3
        assert [p.name for p in Path(folder).iterdir()] == ["BART_sample_00001.png"]
    assert lib.bart_print_tree_illustrations(model, (folder + "/gone").encode(), None, None) == 2
    assert b"cannot write the file" in lib.bart_last_error()
    assert text_of(lib.bart_tree_illustrations_message, model) == f"printing the illustrations of the trees of {num} posterior samples, which is slow...\n"


models = {}
for name in ("regression", "classification"):
    models[name] = ptr()
    check(lib.bart_load(str(reference / name / "model.bart").encode(), c.byref(models[name])))
for name in ("mixed", "mixed_class", "censored", "ordinal", "heteroskedastic", "of_log", "of_log_mixed"):
    whole = ptr()
    check(lib.bart_extended_load(str(reference / "extended" / (name + ".bart")).encode(), c.byref(whole)))
    models[name] = ptr()
    check(lib.bart_extended_trees(whole, c.byref(models[name])))
data = list(csv.DictReader(open(reference / "regression" / "data.csv")))
n = len(data)
columns = {"x1": [float(r["x1"]) for r in data], "x2": [float(r["x2"]) for r in data], "group": [r["group"] for r in data]}
y = [float(r["y"]) for r in data]


def fit(columns, y, **given):
    model = ptr()
    o = options_default(num_chains=1, has_seed=1, seed=5, **given)
    check(lib.bart_fit(table_of(columns, n), array(f64, y), c.byref(o), 2, None, None, c.byref(model)))
    return model


models["small"] = fit(columns, y, num_trees=3, num_burn_in=50, num_samples=4)
# a model of log(y): the trees of an extended model, whose leaf values are on the scale of log(y)
whole = ptr()
o = options_default(num_chains=1, has_seed=1, seed=5, num_trees=3, num_burn_in=50, num_samples=4, response_transform=1)
check(lib.bart_fit_extended(table_of(columns, n), array(f64, [v - min(y) + 1 for v in y]), None, c.byref(o), None, 2, None, None, c.byref(whole)))
models["small_log"] = ptr()
check(lib.bart_extended_trees(whole, c.byref(models["small_log"])))
models["stump"] = fit(columns, y, num_trees=1, num_burn_in=0, num_samples=2, alpha=1e-6)
models["deep"] = fit({"x1": columns["x1"], "x2": [1e-5 * v for v in columns["x2"]]}, [1e6 * v for v in y], num_trees=2, num_burn_in=200, num_samples=2, alpha=0.99, beta=0.1)
models["many"] = fit(columns, y, num_trees=200, num_burn_in=50, num_samples=1)
assert set(models) == {name for name, _ in sizes}
for name, model in models.items():
    compare(name, model)
for name in ("small", "stump", "deep"):
    files(model=models[name], name=name)
size = c.c_size_t()
for sample in (-1, 4):
    refused(lib.bart_tree_illustration(models["small"], sample, None, c.byref(size)), "no such sample")
refused(lib.bart_print_tree_illustrations(None, b".", None, None), "no model")
size.value = 10
refused(lib.bart_tree_illustration(models["small"], 0, c.create_string_buffer(10), c.byref(size)), "too small")
if len(sys.argv) > 3:
    for name, model in models.items():
        (Path(sys.argv[3]) / f"{name}.png").write_bytes(picture(model, 1))
for model in models.values():
    lib.bart_free(model)
print("illustrations ok:", len(sizes), "pictures")
