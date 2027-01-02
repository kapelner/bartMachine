"""Runs the vignette (doc/Vignette.m) in Octave and compares every number it shows with the number that R's vignette prints for the same block of
code.

    python3 doc/check_vignette.py                   # runs Vignette.m in Octave (the MEX file must be built), then compares
    python3 doc/check_vignette.py --no-run          # compares the numbers of the last run (doc/vignette_numbers.json, git-ignored)
    python3 doc/check_vignette.py --numbers FILE    # compares the numbers in FILE, e.g. of a run in MATLAB

R's numbers are in bindings/vignette/r_outputs.txt, which scripts/vignette/run_examples.R writes: for every block of code of R's vignette, a section
"##### line N" with what it prints now ("----- now"). The vignette records its numbers by that line N. A number agrees if it rounds to R's printed one,
to R's printed digits. A few numbers are only in the text of R's vignette (R's code shows them in a figure or not at all); those are compared with the
text, and the table says so. The toolbox has no Shapiro-Wilk test: the vignette takes its p value from the title of the QQ plot, to three decimals
("shapiro3"), which is compared with R's rounded to three decimals. Exits with 1 if any number differs or is missing.

The SPEC is that of python/docs/check_vignette.py (each package has its own copy)."""
import json
import os
import re
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent.parent
R_OUTPUTS = REPO / "bindings" / "vignette" / "r_outputs.txt"
NUMBERS = HERE / "vignette_numbers.json"

# What R prints, by the line of the block of R's vignette and the name the vignette gives the number:
#   ("re", pattern)    the numbers that the pattern's groups match in R's output, in order (findall)
#   ("all", [a, b])    all numbers of R's output, without the [1] and [1,] that mark rows, from a to b (None: to the end)
#   ("words", pattern) the words in quotes that the pattern's group matches, or all (None; R prints character vectors so)
#   ("text", values)   numbers in the text of R's vignette, for numbers that R's code does not print
SPEC = {
    "921": {"table": ("rows_drop_first", r"^\d+\s")},
    "981": {"table": ("rows_drop_first", r"^\d+\s")},
    "1119": {"table": ("rows_drop_first", r"^\d+\s")},
    "1133": {"table": ("rows_drop_first", r"^\d+\s")},
    "1155": {"rmse": ("all", [0, None])},
    "1176": {"table": ("rows_drop_first", r"^\d+\s")},
    "1191": {"table": ("rows_drop_first", r"^\d+\s")},
    "638": {"summary": ("summary", None)},
    "694": {
        "y_hat": ("re_block", r"\$y_hat\n(.*?)\n\n"),
        "L1_err": ("re", r"\$L1_err\n\[1\] ([\d.]+)"),
        "L2_err": ("re", r"\$L2_err\n\[1\] ([\d.]+)"),
        "rmse": ("re", r"\$rmse\n\[1\] ([\d.]+)"),
        "PseudoRsq": ("re", r"\$PseudoRsq\n\[1\] ([\d.]+)"),
    },
    "780": {"k": ("re", r"CV win: k: ([\d.]+)"), "nu": ("re", r"CV win: k: [\d.]+ nu, q: ([\d.]+),"), "q": ("re", r"CV win: k: [\d.]+ nu, q: [\d.]+, ([\d.]+)"),
            "num_trees": ("re", r"CV win: .* m: (\d+)")},
    "804": {
        "L1_err": ("re", r"\$L1_err\n\[1\] ([\d.]+)"),
        "L2_err": ("re", r"\$L2_err\n\[1\] ([\d.]+)"),
        "rmse": ("re", r"\$rmse\n\[1\] ([\d.]+)"),
        "PseudoRsq": ("re", r"\$PseudoRsq\n\[1\] ([\d.]+)"),
    },
    "819": {"min_oos_error": ("all", [2, None])},
    "890": {"y_hat": ("all", [0, None])},
    "2274": {"pval": ("re", r"\[1\] ([\d.]+)")},
    "1321": {"sigsq_rhat": ("re", r"sigsq\s+R-hat\s+([\d.]+)"), "sigsq_ess_bulk": ("re", r"sigsq\s+R-hat\s+[\d.]+\s+ESS bulk\s+(\d+)"),
            "sigsq_ess_tail": ("re", r"sigsq\s+R-hat\s+[\d.]+\s+ESS bulk\s+\d+\s+ESS tail\s+(\d+)"),
            "num_leaves": ("re", r"num_leaves\s+R-hat\s+([\d.]+)\s+ESS bulk\s+(\d+)\s+ESS tail\s+(\d+)"),
            "f_x_max_rhat": ("re", r"R-hat: median [\d.]+, max ([\d.]+)")},
    "1413": {"smooth": ("re", r"smooth\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)"), "jumps": ("re", r"jumps\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "1471": {"sigsq": ("re", r"\n1\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)"),
             "num_leaves": ("re", r"\n2\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    # Building in the background
    "1588": {"rhat": ("re", r"(\S+e[-+]\d+)\s+\S+e[-+]\d+"), "sampling_error": ("re", r"\S+e[-+]\d+\s+(\S+e[-+]\d+)")},
    "1657": {"natural": ("re", r"natural end\s+(\d+)\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "1681": {"same": ("logical", None)},
    "1725": {"ci": ("all", [0, None])},
    "1733": {"pi": ("all", [0, None])},
    "1771": {"coverage": ("all", [0, None])},
    "1778": {"coverage": ("all", [0, None])},
    "1874": {"table": ("rows_drop_first", r"^\d+\s")},
    "1895": {"table": ("rows_drop_first", r"^\d+\s")},
    "1953": {"table": ("rows_drop_first", r"^\d+\s")},
    "1973": {"table": ("re", r"(?:poisson|nb)\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+(\d+)")},
    "1995": {"table": ("re", r"[<>]=? [\d.]+\s+(\d+)\s+([-\d.]+)\s+([\d.]+)")},
    "2026": {"table": ("re", r"([\d.]+)\s+(?:TRUE|FALSE)\s+(\d+)")},
    "2088": {"props": ("all", [0, None]), "names": ("names_row", None)},
    "2198": {"pvals": ("re", r"p_val =\s+([\d.e-]+)")},
    "2331": {"prices": ("text", ["9.39e3", "1.158e4"])},  # "$9,390 to $11,580": to tens of dollars
    "2454": {"summary": ("summary", None)},
    "2488": {"names": ("text_words", ["engine_location_rear", "engine_type_rotor", "fuel_system_4bbl", "fuel_system_spfi", "M_normalized_losses",
                                      "M_bore", "M_stroke", "M_horsepower", "M_peak_rpm"])},
    "2521": {"ci": ("all", [0, None])},
    "2529": {"ci": ("all", [0, None])},
    "2559": {"names": ("words", None)},
    "2569": {"names": ("words", None)},
    "2575": {"names": ("words", None)},
    "2622": {"best_method": ("words", r"\$best_method\n(.*?)\n\n"), "names": ("words", r"\$important_vars_cv\n(.*?)\n\n")},
    "2715": {"rmse": ("all", [-1, None])},
    "2724": {"rmse": ("all", [0, None])},
    "2742": {"rmse": ("all", [-1, None])},
    "2749": {"weights": ("rows", r"^\d\."), "names": ("names_row", None)},
    "2864": {"rmse": ("all", [-1, None])},
    "2875": {"rmse": ("all", [0, None])},
    "2901": {"rmse": ("all", [-1, None])},
    "2917": {"rmse": ("all", [0, None])},
    # Extensions of the model
    "2954": {"beta": ("all", [-3, None])},
    "2971": {"correlation": ("all", [0, None])},
    "2994": {"table": ("re", r"(?:aft|naive)\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "3026": {"survival": ("rows", r"^\[\d+,\]")},
    "3036": {"median": ("rows_drop_first", r"^\d+\s")},
    "3066": {"sd": ("all", [0, None])},
    "3079": {"pi": ("rows", r"^\[\d+,\]")},
    "3141": {"errors": ("all", [0, None])},
    "3156": {"coverage": ("re", r"(?:plain|heteroskedastic)\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "3179": {"table": ("rows_drop_first", r"^\d+\s")},
    "3193": {"table": ("rows_drop_first", r"^\d+\s")},
    "3271": {"table": ("rows_drop_first", r"^\d+\s")},
    "3295": {"beyond": ("all", [0, None])},
    "3321": {"table": ("rows_drop_first", r"^\d+\s")},
    "3339": {"misses": ("re", r"(?:any_shape|normal)\s+([\d.]+)\s+([\d.]+)")},
    "3368": {"table": ("rows_drop_first", r"^\d+\s")},
    "3384": {"kappa": ("all", [-3, None])},
    "3411": {"rmse": ("all", [-1, None])},
    "3449": {"y_hat": ("all", [0, None])},
    "3526": {"size": ("all", [0, 1]), "same": ("logical", None)},
    "3610": {"same": ("logical", None)},
    "3662": {"k": ("re", r"CV win: k: ([\d.]+)"), "num_trees": ("re", r"CV win: .* m: (\d+)")},
    "3673": {"summary": ("summary", None)},
    "3702": {"table": ("table", None)},
    "3742": {"summary": ("summary", None)},
    "3774": {"table": ("table", None)},
    "3784": {"brier_score": ("re", r"\$brier_score\n\[1\] ([\d.]+)"), "log_loss": ("re", r"\$log_loss\n\[1\] ([\d.]+)")},
    "3805": {"prob": ("all", [0, None])},
    "3811": {"labels": ("labels", None)},
    "3834": {"pval": ("re", r"p_val =\s+([\d.e-]+)")},
    "3882": {"ci": ("all", [0, None])},
    "3901": {"table": ("rows_drop_first", r"^\d+\s")},
    # More than two classes, ordinal responses
    "3950": {"probabilities": ("rows", r"^\[\d+,\]")},
    "3964": {"errors": ("all", [0, None])},
    "3999": {"errors": ("all", [0, None])},
    "4030": {"cv_stats": ("rows", r"^\[\d+,\]")},
    "4043": {"pd": ("rows", r"^\[\d+,\]")},
    "4056": {"p_value": ("all", [0, None])},
    "4095": {"probabilities": ("rows", r"^\[\d+,\]")},
    "4110": {"cutpoints": ("all", [-3, None])},
    # Models built on the fits
    "4155": {"estimates": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)"), "treated": ("re", r"\((\d+) treated\)"),
             "flagged": ("re", r"flags (\d+) units")},
    "4188": {"tidy": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)")},
    "4234": {"balance": ("re", r"x\d\s+([-\d.]+)\s+([-\d.]+)")},
    "4243": {"sensitivity": ("all", [1, None])},
    "4251": {"benchmarks": ("re", r"x\d\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)")},
    "4287": {"estimates": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)"), "treated": ("re", r"\((\d+) treated\)"),
             "flagged": ("re", r"flags (\d+) units")},
    "4319": {"ate": ("all", [-3, None])},
    "4334": {"effects": ("all", [0, None])},
    "4360": {"times": ("re_block", r"^([^\n]*)\n"), "survival": ("rows", r"^\[\d+,\]")},
    "4375": {"median": ("rows_drop_first", r"^\d+\s")},
    "4383": {"rmst": ("rows_drop_first", r"^\d+\s")},
    "4402": {"average": ("re", r"average\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)")},
    "4415": {"concordance": ("re", r"concordance\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)"),
             "brier": ("re", r"(?:integrated_brier|integrated_brier_km|scaled_brier)\s+([\d.]+)"),
             "risk_groups": ("re", r"(?:risk\)|\n\s+2|\n\s+all)\s+(\d+)\s+(\d+)\s+([\d.]+)\s+([-\d.]+)\s+([\d.]+)")},
    "4454": {"times": ("re_block", r", , event_1\n\n([^\n]*)\n"), "event_1": ("re_block", r", , event_1\n\n[^\n]*\n(.*?)\n\n"),
             "event_2": ("re_block", r", , event_2\n\n[^\n]*\n(.*?)\n\n")},
    "4491": {"table": ("rows_drop_first", r"^\d+\s")},
    "4525": {"summary": ("rows_drop_first", r"^\d+\s")},
    "4568": {"estimates": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)")},
    "4586": {"range": ("all", [0, None])},
    "5342": {"y_hat": ("all", [0, None])},
}
NUMBER = r"-?\d+(?:\.\d+)?(?:e[-+]?\d+)?"


def r_blocks():
    """{line: what R prints now} from r_outputs.txt"""
    blocks = {}
    for part in re.split(r"^##### line ", R_OUTPUTS.read_text(), flags=re.M)[1:]:
        line = part.split(None, 1)[0]
        if "----- now\n" in part:  # the file also lists the blocks without their outputs: those are not R's outputs
            blocks[line] = part.split("----- now\n", 1)[1]
    return blocks


def numbers_of(text):
    text = re.sub(r"\[\d*,?\d*\]", " ", text)
    return re.findall(NUMBER, text)


def r_values(spec, text):
    """R's printed values, as strings"""
    how, arg = spec
    if how == "re":
        found = re.findall(arg, text, flags=re.S)
        return [v for item in found for v in (item if isinstance(item, tuple) else (item,))]
    if how == "re3":  # R's number rounded to three decimals, as the title of the toolbox's QQ plot shows it
        return [f"{round(float(v), 3):.3f}" for v in re.findall(arg, text)]
    if how == "re_block":
        match = re.search(arg, text + "\n\n", flags=re.S)
        return numbers_of(match.group(1)) if match else []
    if how == "all":
        values = numbers_of(text)
        return values[arg[0]:arg[1]]
    if how == "rows":  # the numbers of the lines that the pattern matches (a matrix's rows), without R's row labels
        return [v for line in text.split("\n") if re.match(arg, line) for v in numbers_of(line)]
    if how == "rows_drop_first":  # the same without the first number of each line (a data frame's row name)
        return [v for line in text.split("\n") if re.match(arg, line) for v in numbers_of(line)[1:]]
    if how == "words":
        words = re.findall(r'"([^"]*)"', re.search(arg, text + "\n\n", flags=re.S).group(1) if arg else text)
        return [re.sub(r"^important_vars_(\w+)_names$", r"\1", word) for word in words]  # a rule of selection, as the packages name it
    if how == "names_row":
        lines = [line for line in text.strip().split("\n") if re.search("[A-Za-z]", line)]
        return lines[-1].split() if lines else []
    if how == "summary":  # the text of R's print(model), from its first line, without the blank lines at its end
        lines = text.split("\n")
        first = next((i for i, l in enumerate(lines) if l.startswith("bartMachine v")), len(lines))
        lines = lines[first:]
        while lines and not lines[-1].strip():
            lines.pop()
        return lines
    if how == "logical":
        return ["1" if "TRUE" in text else "0"]
    if how == "labels":
        lines = [line for line in text.strip().split("\n") if line.strip() and not line.startswith("Levels")]
        return lines[0].replace("[1]", "").split() if lines else []
    if how == "table":  # a matrix that R prints with a header: the numbers of its rows
        rows = [line for line in text.split("\n") if re.match(r"\s*(actual |use errors|\[\d+,\])", line)]
        values = []
        for row in rows:
            values += numbers_of(re.sub(r"^\S*(?:actual|use) \S*|^\[\d+,\]", "", row.strip()))
        return values
    raise ValueError(how)


def agrees(value, printed):
    """Whether value rounds to R's printed number, to its digits"""
    mantissa, _, exponent = printed.partition("e")
    decimals = len(mantissa.split(".")[1]) if "." in mantissa else 0
    unit = 10.0 ** (int(exponent or 0) - decimals)  # of the last printed digit
    return abs(float(value) - float(printed)) <= 0.5 * unit * (1 + 1e-9)


def compare(numbers):
    blocks = r_blocks()
    failures = 0
    for line, specs in SPEC.items():
        for name, spec in specs.items():
            ours = numbers.get(line, {}).get(name)
            if ours is None:
                print(f"MISSING  line {line} {name}: the vignette did not record it")
                failures += 1
                continue
            how = spec[0]
            if how in ("text", "text_words"):
                printed, source = spec[1], "R's text"
            elif line not in blocks:
                print(f"NO R     line {line} {name}: not in r_outputs.txt (yet)")
                failures += 1
                continue
            else:
                printed, source = r_values(spec, blocks[line]), "r_outputs"
            if how == "summary":  # the whole text, line by line, with the time of the build masked
                masked = lambda lines: [re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", l) for l in lines]  # noqa: E731
                ours = list(ours)
                while ours and not ours[-1].strip():
                    ours.pop()
                ok = masked(ours) == masked(printed)
                if not ok:
                    for a, b in zip(masked(ours) + [""] * len(printed), masked(printed) + [""] * len(ours)):
                        if a != b:
                            print(f"         ours: {a!r}\n         R:    {b!r}")
                            break
                print(f"{'same' if ok else 'DIFFERS':8s} line {line} {name} ({source}): {len(printed)} lines of R's print(model)")
                failures += not ok
                continue
            if how in ("words", "names_row", "labels", "text_words"):
                ok = [str(v) for v in ours] == printed
            else:
                ok = len(ours) == len(printed) and all(agrees(v, p) for v, p in zip(ours, printed))
            failures += not ok
            shown = ours if len(ours) <= 8 else ours[:4] + ["..."]
            r_shown = printed if len(printed) <= 8 else printed[:4] + ["..."]
            print(f"{'same' if ok else 'DIFFERS':8s} line {line} {name} ({source}): ours {shown}, R {r_shown}")
    return failures


def rebuild_page():
    """The published page of the vignette (html/Vignette.html, as publish('Vignette.m') makes it) is built again, so that it is never older than
    the vignette: with MATLAB if there is one (`matlab` on the PATH, or /usr/local/bin/matlab), whose page has the figures, else with Octave,
    whose page has none. Not on CI, where the docs workflow builds it."""
    import shutil

    if os.environ.get("CI"):
        return
    publish = ("set(0, 'DefaultFigureVisible', 'off'); addpath(fileparts(pwd)); "
               "publish('Vignette.m', 'outputDir', fullfile(fileparts(pwd), 'html'), 'format', 'html');")
    env = dict(os.environ, BARTMACHINE_VIGNETTE_NUMBERS="", MKL_THREADING_LAYER=os.environ.get("MKL_THREADING_LAYER", "GNU"))
    matlab = shutil.which("matlab") or ("/usr/local/bin/matlab" if os.path.exists("/usr/local/bin/matlab") else None)
    if matlab:
        # figures stay visible: publish captures only those (in -batch nothing opens on a screen)
        result = subprocess.run([matlab, "-batch", publish.replace("set(0, 'DefaultFigureVisible', 'off'); ", "")], cwd=HERE, env=env,
                                stdin=subprocess.DEVNULL)
        if result.returncode == 0:
            print("rebuilt the published page with MATLAB, html/Vignette.html")
            return
        print("MATLAB could not publish the vignette: trying Octave")
    result = subprocess.run(["octave", "--norc", "--no-gui", "--quiet", "--eval", publish], cwd=HERE, env=env)
    print("rebuilt the published page with Octave (no figures), html/Vignette.html" if result.returncode == 0
          else "could not rebuild the published page (publish failed)")


def main():
    numbers_file = NUMBERS
    if "--numbers" in sys.argv:
        numbers_file = Path(sys.argv[sys.argv.index("--numbers") + 1])
    elif "--no-run" not in sys.argv:
        subprocess.run([sys.executable, str(HERE / "make_vignette.py")], check=True)
        # MKL_THREADING_LAYER=GNU: Octave on a system whose BLAS is Intel's MKL (Intel threading layer) crashed in pinv; with GNU's threads it
        # does not (the setting does nothing without MKL)
        env = dict(os.environ, BARTMACHINE_VIGNETTE_NUMBERS=str(NUMBERS), MKL_THREADING_LAYER=os.environ.get("MKL_THREADING_LAYER", "GNU"))
        script = "set(0, 'DefaultFigureVisible', 'off'); addpath(fileparts(pwd)); run('Vignette.m');"
        subprocess.run(["octave", "--norc", "--no-gui", "--quiet", "--eval", script], check=True, env=env, cwd=HERE)
        rebuild_page()
    numbers = json.loads(numbers_file.read_text())
    # MATLAB's jsonencode: keys L590, scalars not in lists
    numbers = {line.lstrip("L"): {name: v if isinstance(v, list) else [v] for name, v in values.items()} for line, values in numbers.items()}
    failures = compare(numbers)
    print(f"{failures} number(s) differ or are missing" if failures else "every number equals R's")
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
