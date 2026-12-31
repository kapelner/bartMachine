# What is done with many models of an ordinal response, and the partial dependence of one: the methods of k_fold_cv(), bart_machine_cv() and the others for a y with `levels`

const ORDINAL_LOSSES = merge(LOSSES, (; rps = 3))
const ORDINAL_OPTIONS = (:levels, :ordinal_link, :linear_covariates, :random_intercepts)

# The keywords of an ordinal response among those given, or nothing without `levels`, and the others
function ordinal_part(options)
    given = (; options...)
    own = NamedTuple{filter(in(ORDINAL_OPTIONS), keys(given))}(given)
    rest = NamedTuple{filter(!in(ORDINAL_OPTIONS), keys(given))}(given)
    if get(own, :levels, nothing) === nothing
        for (name, value) in pairs(own)
            value === nothing || throw(ArgumentError("$name is for an ordinal response here: give its levels from the lowest to the highest"))
        end
        return nothing, rest
    end
    return own, rest
end

"Calls `f(table, codes, labels, num_labels, options, extended_options, num_threads)` with the arguments of C that the functions for an ordinal response share"
function with_ordinal_problem(f, X, y, options; levels, ordinal_link = :probit, linear_covariates = String[], random_intercepts = nothing)
    data = Data(X)
    any(ismissing, y) && throw(ArgumentError("the response has missing values"))
    length(y) == data.num_rows || throw(ArgumentError("the response has $(length(y)) rows and the data have $(data.num_rows)"))
    labels = String[string(l) for l in levels]
    allunique(labels) || throw(ArgumentError("the levels must be different"))
    code_of_level = Dict(l => Int32(i - 1) for (i, l) in enumerate(labels))
    codes = Int32[get(() -> throw(ArgumentError("$(repr(v)) is not one of the levels")), code_of_level, string(v)) for v in y]
    names = [pointer(label) for label in labels]
    GC.@preserve labels names codes with_table(data) do table
        with_options(options, data, false) do c, threads
            with_extended_options(; linear_covariates, random_intercepts, ordinal_link) do e
                f(table, pointer(codes), address(names), length(names), c, e, threads)
            end
        end
    end
end

no_target(target) = target === nothing || throw(ArgumentError("target is for a response of two classes, and y is ordinal"))

function ordinal_features(table, c, e)
    size = Ref{Csize_t}(0)
    names_into(names) = engine() do _, _
        ccall(sym(:bart_ordinal_feature_names_of), Int32, (Ptr{Cvoid}, Ref{COptions}, Ref{CExtendedOptions}, Ptr{UInt8}, Ref{Csize_t}), table, c, e, names, size)
    end
    names_into(C_NULL)
    names = Vector{UInt8}(undef, size[])
    names_into(names)
    return String.(split(String(names[1:size[]]), '\0'; keepempty = false))
end

function ordinal_k_fold_cv(X, y, ordinal, options; points, k, q, nu, alpha, trees, k_folds, folds_vec, loss_function, progress, stop)
    o = merged(options)
    num_rows = length(y)
    fold, num_folds = folds_of(folds_vec, k_folds, num_rows)
    chosen_loss = code_of(:loss_function, ORDINAL_LOSSES, something(loss_function, :rps))
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve k q nu alpha trees fold begin
        c_grid = Ref((Int32(length(points)), address(k), address(q), address(nu), address(alpha), address(trees)))
        with_ordinal_problem(X, y, o; ordinal...) do table, codes, names, num_names, c, e, threads
            engine(; progress, stop) do progress, user
                ccall(sym(:bart_ordinal_k_fold_cv), Int32,
                    (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Ptr{Cvoid}, Ptr{Int32}, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid},
                     Ref{Ptr{Cvoid}}),
                    table, codes, names, num_names, c, e, c_grid, address(fold), num_folds, chosen_loss, threads, progress, user, out)
            end
        end
    end
    r = take_results(out[])
    levels = collect(ordinal.levels)
    K = length(levels)
    return (; predictions = reshape(r.phat, num_rows, K, :), points, folds = Int.(r.folds), classes = levels, predicted = levels[Int.(reshape(r.y_hat, num_rows, :)) .+ 1],
        confusion_matrix = reshape(r.confusion_matrix, K + 1, K + 1, :), r.misclassification_error, r.ranked_probability_score, r.brier_score, r.log_loss, r.oos_error,
        best = isnan(r.best[1]) ? nothing : Int(r.best[1]) + 1)
end

function fit_ordinal_cv(X, y, ordinal, cv, progress, stop, verbose, print_tree_illustrations, wait, options)
    out, stats = Ref{Ptr{Cvoid}}(C_NULL), Ref{Ptr{Cvoid}}(C_NULL)
    o = merged(options)
    with_ordinal_problem(X, y, o; ordinal...) do table, codes, names, num_names, c, e, threads
        with_cv_options(length(y); cv..., loss_function = something(cv.loss_function, :rps), losses = ORDINAL_LOSSES) do c_cv
            illustrate_it(model) = print_tree_illustrations && illustrate(tree_model(model), stop, verbose)
            wait || return start_cv((pointer, _) -> BartExtendedModel(pointer, threads), illustrate_it, verbose) do out
                ccall(sym(:bart_fit_ordinal_cv_start), Int32,
                    (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Ref{CCvOptions}, Int32, Ref{Ptr{Cvoid}}),
                    table, codes, names, num_names, c, e, c_cv, threads, out)
            end
            messages(r) = verbose && show_message(engine_text((buffer, size) -> ccall(sym(:bart_ordinal_cv_messages), Int32,
                (Ref{COptions}, Ref{CExtendedOptions}, Ref{CCvOptions}, Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), c, e, c_cv, r, buffer, size)))
            messages(C_NULL)
            engine(; progress, stop) do progress, user
                ccall(sym(:bart_fit_ordinal_cv), Int32,
                    (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Ref{CCvOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}},
                     Ref{Ptr{Cvoid}}),
                    table, codes, names, num_names, c, e, c_cv, threads, progress, user, out, stats)
            end
            result = cv_result(BartExtendedModel(out[], threads), first(results_after(messages, stats[])))
            if verbose  # then what R prints of the model that is built with the chosen setting
                cuts = result.cv_stats.num_cuts[1]
                best = merge(o, (; num_trees = Int(result.cv_stats.num_trees[1]), num_cuts = isnan(cuts) ? 0 : Int(cuts)))
                with_ordinal_problem(X, y, best; ordinal...) do table, _, _, _, chosen, e, _
                    show_message(extended_fit_messages(table, chosen, e, true, "1", false))
                end
            end
            illustrate_it(result.model)
            result
        end
    end
end

function ordinal_permutation_test(X, y, ordinal, columns, num_permutations, stop_alpha, progress, stop, options)
    data = Data(X)
    positions = Int32[position(data, name) - 1 for name in columns]
    fit, p_value, permuted = Ref(NaN), Ref(NaN), Vector{Float64}(undef, num_permutations)
    stop_after, done = permutation_stop_after(stop_alpha, num_permutations), Ref{Int32}(0)
    with_ordinal_problem(X, y, merged(options); ordinal...) do table, codes, names, num_names, c, e, threads
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_ordinal_permutation_test), Int32,
                (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Ptr{Int32}, Int32, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Float64},
                 Ptr{Float64}, Ref{Int32}, Ref{Float64}),
                table, codes, names, num_names, c, e, positions, length(positions), int32(:num_permutations, num_permutations), stop_after, threads, progress, user, fit,
                permuted, done, p_value)
        end
    end
    return (; fit = fit[], permuted_fits = permuted[1:done[]], p_value = p_value[], ordinal = true, columns = [data.columns[j + 1].name for j in positions])
end

# The names of the features and the results of one of the functions of the engine, called by call(problem..., threads, progress, user, out)
function ordinal_results(call, X, y, ordinal, o, progress, stop)
    features, out = String[], Ref{Ptr{Cvoid}}(C_NULL)
    with_ordinal_problem(X, y, o; ordinal...) do table, codes, names, num_names, c, e, threads
        features = ordinal_features(table, c, e)
        engine((progress, user) -> call(table, codes, names, num_names, c, e, threads, progress, user, out); progress, stop)
    end
    return features, take_results(out[])
end

ordinal_replicate_inclusion(X, y, ordinal, o, num_replicates, count_trees, progress, stop) =
    ordinal_results(X, y, ordinal, o, progress, stop) do table, codes, names, num_names, c, e, threads, progress, user, out
        ccall(sym(:bart_ordinal_replicate_inclusion), Int32,
            (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
            table, codes, names, num_names, c, e, int32(:num_replicates, num_replicates), count_trees, threads, progress, user, out)
    end

ordinal_replicate_interactions(X, y, ordinal, o, num_replicates, progress, stop) =
    ordinal_results(X, y, ordinal, o, progress, stop) do table, codes, names, num_names, c, e, threads, progress, user, out
        ccall(sym(:bart_ordinal_replicate_interactions), Int32,
            (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
            table, codes, names, num_names, c, e, int32(:num_replicates, num_replicates), threads, progress, user, out)
    end

ordinal_select_variables(X, y, ordinal, o, num_replicates, num_permutations, num_trees, alpha, progress, stop) =
    ordinal_results(X, y, ordinal, o, progress, stop) do table, codes, names, num_names, c, e, threads, progress, user, out
        ccall(sym(:bart_ordinal_select_variables), Int32,
            (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Int32, Int32, Int32, Float64, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
            table, codes, names, num_names, c, e, int32(:num_replicates, num_replicates), int32(:num_permutations, num_permutations), int32(:num_trees, num_trees), alpha,
            threads, progress, user, out)
    end

function ordinal_select_variables_cv(X, y, ordinal, o, fold, num_folds, num_replicates, num_permutations, num_trees, alpha, num_trees_final, progress, stop)
    GC.@preserve fold ordinal_results(X, y, ordinal, o, progress, stop) do table, codes, names, num_names, c, e, threads, progress, user, out
        ccall(sym(:bart_ordinal_select_variables_cv), Int32,
            (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Ptr{Int32}, Int32, Int32, Int32, Int32, Float64, Int32, Int32, Ptr{Cvoid},
             Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
            table, codes, names, num_names, c, e, address(fold), num_folds, int32(:num_replicates, num_replicates), int32(:num_permutations, num_permutations),
            int32(:num_trees, num_trees), alpha, int32(:num_trees_final, num_trees_final), threads, progress, user, out)
    end
end

"""
    pd_plot(model::BartExtendedModel, X, j, values; conf_level = 0.95, plot = true, stop = nothing)

R's `pd_plot()` of an ordinal model: the average over the rows of `X` of the probability of every level when `j` has each of `values`, an array values × draws × levels
(`averages`), the same of the latent mean (`latent`, values × draws), whose larger values mean higher levels, and the `figure` of the probabilities, a panel per level. `j` is a
feature of [`tree_model`](@ref) (its name or position) or the name of one of the [`linear_covariates`](@ref). Returns `(; values, averages, latent, figure)`.
"""
function pd_plot(model::BartExtendedModel, X, j, values::AbstractVector{<:Real}; conf_level::Real = 0.95, plot::Bool = true, stop = nothing)
    kind(model) === :ordinal || throw(ArgumentError("pd_plot is for ordinal models here: R has none for the others with additions to the sampler"))
    features = [feature_names(tree_model(model)); linear_covariates(model)]
    at = j isa Integer ? Int(j) : something(findfirst(==(String(j)), features), 0)
    at in eachindex(features) || throw(ArgumentError("the model has no feature $(repr(j))"))
    values = convert(Vector{Float64}, values)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model with_table(Data(X)) do table
        engine(; stop) do _, _
            ccall(sym(:bart_ordinal_partial_dependence), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}, Int32, Int32, Ref{Ptr{Cvoid}}),
                handle(model), table, at - 1, values, length(values), int32(:num_threads, model.num_threads), out)
        end
    end
    r = take_results(out[])
    averages = reshape(r.averages, length(values), num_samples(model), :)
    figure = plot ? partial_dependence_figure(values, averages, features[at]; classes = class_names(model), conf_level) : nothing
    return (; values, averages, r.latent, figure)
end
