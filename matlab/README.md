# bartmachine for MATLAB and GNU Octave

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation, partial dependence and the plots of the R package. The toolbox is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine) behind a MEX file: the same data, options and seed give the same model, bit for bit, as in R,
Python, JavaScript, Ruby and the other languages, and a model saved in one is read by all.

```matlab
X = rand(200, 3);  y = 10 * sin(pi * X(:, 1) .* X(:, 2)) + randn(200, 1);
model = bartmachine.fit(X, y, 'Seed', 1, 'NumChains', 4);

model                                                       % R's print(model): its summary (also summary(model))
yhat = predict(model, X);                                   % the posterior mean
ends = predictionIntervals(model, X, 'ConfLevel', 0.9);      % for new responses
plotConvergenceDiagnostics(model);
save(model, 'model.bart');                                  % for any language
```

## Installing

**MATLAB (R2023b or later), nothing to compile:** download `bartmachine-X.Y.Z-full.mltbx` from the
[GitHub release of bartMachine](https://github.com/kapelner/bartMachine/releases) with the tag `matlab-vX.Y.Z` and open it in MATLAB, or run

```matlab
matlab.addons.toolbox.installToolbox('bartmachine-X.Y.Z-full.mltbx')
bartmachine.engineVersion()                                 % the toolbox is on the path and its MEX file loads
```

The compiled MEX files are inside: Windows, Linux (x86-64, glibc 2.35 or later, as in Ubuntu 22.04, and `libgomp.so.1`), and macOS 11 or later on Apple
silicon and Intel. On another system, or where the MEX file does not load, the toolbox says so and asks you to compile it: go to its folder and
run `make`, as below. The macOS files are not notarized by Apple; if macOS blocks the one you downloaded, the error message has the command that
allows it.

**MATLAB, compiling it yourself:** `bartmachine-X.Y.Z-sources-only.mltbx` is the same toolbox without the MEX files. After installing it, compile once.
That needs a C++17 compiler (`mex -setup C++`):

```matlab
cd(fileparts(fileparts(which('bartmachine.fit')))); make
```

The two files are one toolbox to MATLAB, so it never has both. To change from one to the other, first uninstall the one you have
(`matlab.addons.uninstall('bartmachine')`): MATLAB R2026b otherwise keeps it and says nothing.

**Octave:** install the Octave package of a release with `pkg`, which compiles the MEX file (a C++17 compiler is needed), then load it:

```octave
pkg install "https://github.com/kapelner/bartMachine/releases/download/matlab-v2.3.0/bartmachine-2.3.0.tar.gz"
pkg load bartmachine
```

(There is no release yet. Until the first, `foreign_language_releases/ready_releases.sh matlab octave` builds these files from a checkout, the full
toolbox with the Linux MEX file only.)

**From a checkout, MATLAB (R2019b or later) or Octave:**

1. Put this folder (the one that holds `+bartmachine`) on the path: `addpath('/path/to/bartMachine/matlab')`.
2. Compile the MEX file once: `make`. It needs a C++17 compiler: `mex -setup C++` in MATLAB; Octave (7 or later) uses the
   compiler it was built with. In a checkout of the repository, copy the engine first: `python3 bindings/vendor.py matlab/engine`.

`make('noopenmp')` builds without OpenMP (one thread, same results), which is also what happens on macOS. In MATLAB, Ctrl+C stops a running call
through `utIsInterruptPending`, an undocumented function of MATLAB's own library; `make('nointerrupt')` builds without it. In MATLAB on Linux, GCC's
C++ runtime is linked statically, as MATLAB's own can be older than the compiler's; `make('shared')` links the shared one.

## Documentation

- `doc/GettingStarted.m`, the guide: a worked regression with intervals and checks of convergence, classification, missing values, variable
  importance and selection, cross-validation, partial dependence, saving models, more than two classes, causal effects, survival and
  hurdle models, speed and how to cite. With `doc` on the path,
  `publish('GettingStarted.m')` makes a page with its output and figures.
- `doc/Vignette.m`, the counterpart of the vignette of the R package: its sections, data, settings and seeds, with the theory of BART and its
  appendix, and every number R's vignette prints (`doc/check_vignette.py` runs it in Octave and compares them). Run `publish('Vignette.m')` or
  `run('Vignette.m')` from the folder `doc`; it reads the data in `bindings/vignette/data` of the repository and downloads `Pima.te` once.
- `Contents.m` lists every function; `help bartmachine.fit`, `help bartmachine.BartMachine` and the help of every function and method say the rest.

## Data and options

Data are a numeric matrix, a table (MATLAB), or a struct with a field per column (MATLAB and Octave). Columns of texts (cellstr, string,
categorical) are factors; `NaN`, `<undefined>`, `<missing>` and `''` are missing values, which need `'UseMissingData', true`. Options are name-value
pairs in the manner of MathWorks' functions, such as `'NumTrees', 100`; names are taken without regard to case and underscores, so R's
`num_trees` works too. Their defaults are the engine's: `bartmachine.defaultOptions()`.

## More than two classes, and the models built on the fits

A response with three or more classes makes a `bartmachine.MulticlassModel`, as R's `bartMachine` does (`'Method'`: `'probit_independent'`, the
default, `'sequential'` with `'ClassOrder'`, `'probit'` with `'ReferenceClass'`); `predict` gives rows x classes of probabilities, and the file holds
the labels. `bartmachine.fitCausal`, `fitSurvival`, `fitCompetingRisks`, `fitRecurrent` and `fitHurdle` are R's `bart_machine_causal`,
`bart_machine_survival`, `bart_machine_competing_risks`, `bart_machine_recurrent` and `bart_machine_hurdle`, computed by the same engine; they return
a `bartmachine.WrapperModel`, whose `predict` gives a struct of results under R's names. `bartmachine.load` returns the class of a file's kind.
`toBytes(model, 1)` and `save(model, path, 'Version', 1)` write the layout of bartMachine 2.2.

```matlab
causal = bartmachine.fitCausal(X, treatment, y, 'Seed', 1, 'NumChains', 4);
s = summary(causal);              % s.estimates: ATE, ATT, ATC by estimate, sd, lower, upper
r = predict(causal, Xnew);        % r.cate_mean, r.cate_lower, ...
survival = bartmachine.fitSurvival(X, time, event, 'NumTimePoints', 20, 'Seed', 1);
curves = predict(survival, Xnew); % curves.survival_mean (times x rows), curves.rmst_mean, ...
```

## Diagnostics, tests and the nodes

`convergenceDiagnostics(model, X)` is R's `bart_machine_convergence_diagnostics()` (`disp` shows R's text); `bartmachine.linearityTest` and
`'StopAlpha'` of `bartmachine.permutationTest` are R's `linearity_test()` and `stop_alpha`; `leaves`, `sameLeaf`, `projectionWeights` and
`nodeTable` give R's `node_prediction_training_data_indices()`, `get_projection_weights()` and `extract_raw_node_data()`. A model does not keep
its training data, so these take them.

```matlab
d = convergenceDiagnostics(model, X)                        % R-hat, ESS and Geweke z of sigma^2, the leaves and f(x) at 50 rows
t = bartmachine.linearityTest(X, y, 'StopAlpha', 0.05);      % t.PValue
nodes = nodeTable(model, X, 'Sample', 1);                    % a struct of 13 columns, a row per node
w = projectionWeights(model, X, X(1:5, :));                  % 5 x 200: the weight of each training row
```

## Indexing

Every index the toolbox takes or returns is from 1, as MATLAB indexes: posterior samples (`'Sample'`), the trees, nodes, daughters and split
features of `nodeTable` (the root of the first tree is tree 1, node 1), the leaf numbers of `leaves`, features and columns given by number
(`partialDependence`, `'Columns'` of `bartmachine.permutationTest`), the rows of `convergenceDiagnostics` (`'Rows'`, and `row`, `rows`, `chains_f` of
its results), the fold labels of `bartmachine.crossValidate` (1, ..., `NumFolds`), the subjects of the person-time records (`record_subject`) and
the positions in the grid of times (`record_time`). `NaN` marks none (the `left` and `split_feature` of a leaf). The depth of a node is a count,
not an index: 0 at the root.

## MATLAB and Octave

The same code runs in both. The MEX file uses the classic C interface of MEX (`mex.h`), which Octave has, and the helpers are in the subpackage
`+bartmachine/+internal`, because Octave does not look into `private` folders of a package. What differs:

- Tables, categorical and string arrays exist only in MATLAB; in Octave use a struct of columns and cellstr.
- Storing a model in a MAT-file with the built-in `save` works in MATLAB (`saveobj` and `loadobj`). In both, `save(model, path)` writes the engine's
  file.
- Octave draws the plots with its own graphics; without a display it uses gnuplot.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Tests

```matlab
addpath('tests'); runTests
```

runs every test in MATLAB or Octave, the reference models of `../bindings/reference` included, which are compared exactly.
[TESTED.md](TESTED.md) says what was run, and where.

## Citing

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

MIT license. The compiled engine contains parts of Eigen (MPL 2.0), Boost (BSL 1.0) and xoshiro (public domain): see `engine/LICENSES`.
