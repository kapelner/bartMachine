# Notes to the maintainers of the reverse dependencies, for bartMachine 2.1.0 (the first version on CRAN without Java)

Drafts, **not sent**. CRAN asks for notice at least two weeks before a submission that breaks a reverse dependency. They follow
from `scripts/revdep/direct_checks.R`, which calls every function of the seven packages that reaches bartMachine, on
1.4.5 and on 2.0.0 (`compare_direct.R` makes the table).

| Package | With 2.0.0 |
|---|---|
| bartMan | `extractTreeData()` and everything built on it fails: it calls the Java object. A one-line change fixes it (below) |
| bartXViz | `barps()` loses its intervals: it reads the old column names `ci_lower_bd`, `ci_upper_bd`. Everything else works |
| SuperLearner | Works; `SL.bartMachine()` uses an old argument name, which warns and becomes an error in 4.0.0 (below) |
| condvis2, evalITR, MachineShop, vivid | No change needed |

`R CMD check` of all seven gives the same status with 1.4.5 and 2.0.0 (`check_packages.sh`), as no check runs the two functions above.

## To all seven

Subject: bartMachine 2.1.0 without Java

> Dear maintainer,
>
> bartMachine 2.1.0 replaces its Java engine with C++. Java, rJava and `options(java.parameters = ...)` are no longer needed.
> I plan to submit it to CRAN on [DATE]. The functions and their arguments stay, except that the interval functions name their
> columns `ci_lower`, `ci_upper`, `pi_lower` and `pi_upper` (without `_bd`), and that `replace_missing_data_with_x_j_bar`,
> `impute_missingness_with_rf_impute` and `num_rand_samps_in_library` are gone. The same seed gives other random draws.
>
> Some arguments have shorter names, e.g. `num_samples` instead of `num_iterations_after_burn_in`. The old names work with a warning
> until version 4.0.0. NEWS.md has the table.
>
> I ran every function of your package that uses bartMachine with both versions. [RESULT FROM THE TABLE]
>
> You can install it with `install.packages("bartMachine", repos = "https://kapelner.r-universe.dev")`. Please tell me if
> you find a problem or need more time.

## bartMan (Alan Inglis)

> `extract_raw_node_dataSP()` calls the Java method `extractRawNodeInformation` of the model's Java object, which no longer
> exists. `bartMachine::extract_raw_node_data(bart_machine, g)` returns the same nested nodes with the fields that
> `bMachineNode()` collects (`depth`, `isLeaf`, `n_eta`, `is_stump`, `string_location`, `splitAttributeM`, `splitValue`, `y_pred`,
> `left`, `right`), in 1.4.5 as well as in 2.0.0. So this works with both:
>
> ```r
> extract_raw_node_dataSP <- function(bart_machine, g, iter) {
>   bartMachine::extract_raw_node_data(bart_machine, g)
> }
> ```
>
> With this change `extractTreeData()`, `vimpBart()` and `viviBartMatrix()` worked on 2.0.0, and the split counts of the extracted
> trees were those of `get_var_counts_over_chain()`. bartMan then needs rJava no more.

## bartXViz (Dong-eun Lee)

> `barps()` reads the columns `ci_lower_bd` and `ci_upper_bd` of `calc_credible_intervals()`, which are now `ci_lower` and
> `ci_upper`. Setting the names yourself works with every version:
>
> ```r
> ints <- calc_credible_intervals(model, new_data)
> colnames(ints) <- c("ci_lower_bd", "ci_upper_bd")
> ```

## SuperLearner, bartXViz and bartMan: a renamed argument

> Your package calls `bartMachine()` with `num_iterations_after_burn_in = `. From version 2.1.0 on the argument is called `num_samples`. The old name
> still works, with a warning once per session, and becomes an error in version 4.0.0. The component
> `bart_machine$num_iterations_after_burn_in` of a model keeps its name. To work with old and new versions:
>
> ```r
> draws <- if (packageVersion("bartMachine") >= "2.1.0") "num_samples" else "num_iterations_after_burn_in"
> do.call(bartMachine::bartMachine, c(list(X = X, y = y), setNames(list(1000), draws)))
> ```
