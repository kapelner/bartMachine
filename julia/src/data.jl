# Tables and responses in the form of C

# A column: numbers (NaN: missing) or a factor with codes 0, 1, ... (negative: missing)
struct Column
    name::String
    numbers::Vector{Float64}
    codes::Vector{Int32}
    levels::Vector{String}
    is_factor::Bool
end

struct Data
    num_rows::Int
    columns::Vector{Column}
end

is_number(::Type{T}) where {T} = nonmissingtype(T) <: Real && nonmissingtype(T) !== Union{}

# as the engine compares them: by their bytes
by_bytes(labels) = sort!(collect(labels); by = codeunits)

function column(name, values)
    name = String(name)
    T = eltype(values)
    if is_number(T) || (T === Any && all(v -> v === missing || v isa Real, values) && !all(ismissing, values))
        return Column(name, Float64[v === missing ? NaN : Float64(v) for v in values], Int32[], String[], false)
    end
    texts = Union{Missing, String}[v === missing ? missing : string(v) for v in values]
    levels = by_bytes(unique(skipmissing(texts)))
    code_of = Dict(level => Int32(i - 1) for (i, level) in enumerate(levels))
    return Column(name, Float64[], Int32[t === missing ? Int32(-1) : code_of[t] for t in texts], levels, true)
end

"""
The predictors: any table of Tables.jl (a `DataFrame`, a `NamedTuple` of vectors, ...) or a matrix, whose columns are then named `x1`, `x2`, ....
Columns of real numbers are numbers; `missing` and `NaN` are missing values. All other columns (strings, symbols, categorical values) are factors, with
levels sorted by their bytes. A column of nothing but `missing` is a factor.
"""
function Data(X)
    if X isa AbstractMatrix
        columns = [column("x$j", view(X, :, j)) for j in axes(X, 2)]
    elseif Tables.istable(X)
        table = Tables.columns(X)
        columns = [column(name, Tables.getcolumn(table, name)) for name in Tables.columnnames(table)]
    else
        throw(ArgumentError("the data must be a table (Tables.jl) or a matrix, not a $(typeof(X))"))
    end
    isempty(columns) && throw(ArgumentError("the data have no columns"))
    lengths = [c.is_factor ? length(c.codes) : length(c.numbers) for c in columns]
    allequal(lengths) || throw(ArgumentError("the columns of the data have different lengths"))
    allunique(c.name for c in columns) || throw(ArgumentError("two columns of the data have the same name"))
    return Data(lengths[1], columns)
end
Data(X::Data) = X

column_names(data::Data) = [c.name for c in data.columns]

function position(data::Data, name, added = String[])
    j = findfirst(c -> c.name == String(name), data.columns)
    a = findfirst(==(String(name)), added)
    j === nothing && a !== nothing && return length(data.columns) + a
    j === nothing && throw(ArgumentError("the data have no column \"$name\""))
    return j
end

"Calls `f(table)` with the table of C. Making it is cheap: C copies the codes of the factors only."
function with_table(f, data::Data)
    table = ccall(sym(:bart_table_new), Ptr{Cvoid}, (Int32,), data.num_rows)
    table == C_NULL && throw(ArgumentError(unsafe_string(ccall(sym(:bart_last_error), Cstring, ()))))
    # C keeps the addresses of the numbers, so they must not be collected before the table is freed
    GC.@preserve data try
        for c in data.columns
            status = if c.is_factor
                levels = isempty(c.levels) ? C_NULL : c.levels
                ccall(sym(:bart_table_add_factor), Int32, (Ptr{Cvoid}, Cstring, Ptr{Int32}, Ptr{Cstring}, Int32), table, c.name, c.codes, levels, length(c.levels))
            else
                ccall(sym(:bart_table_add_numbers), Int32, (Ptr{Cvoid}, Cstring, Ptr{Float64}), table, c.name, c.numbers)
            end
            status == 0 || throw(ArgumentError(unsafe_string(ccall(sym(:bart_last_error), Cstring, ()))))
        end
        f(table)
    finally
        ccall(sym(:bart_table_free), Cvoid, (Ptr{Cvoid},), table)
    end
end

# A response: numbers, or 1 for the class whose probability is predicted and 0 for the other
struct Response
    y::Vector{Float64}
    classes::Union{Nothing, Tuple{Any, Any}}  # the other class and the target
end

"""
The response: real numbers for regression, anything else (strings, symbols, `Bool`, categorical values) for classification, which needs two
different values. The model predicts the probability of `target`, by default the second class when their texts are sorted by their bytes
(`"yes"` and not `"no"`, `true` and not `false`).
"""
function Response(y::AbstractVector, target = nothing)
    any(ismissing, y) && throw(ArgumentError("the response has missing values"))
    if nonmissingtype(eltype(y)) <: Real && nonmissingtype(eltype(y)) !== Bool && nonmissingtype(eltype(y)) !== Union{}
        target === nothing || throw(ArgumentError("a response of numbers has no target class; for classification give texts or Bool"))
        return Response(Float64.(y), nothing)
    end
    labels = sort!(unique(y); by = v -> codeunits(string(v)))
    length(labels) == 2 || throw(ArgumentError("classification needs two classes, and the response has $(length(labels))"))
    other, chosen = labels
    if target !== nothing
        target in labels || throw(ArgumentError("no row has the class $(repr(target))"))
        isequal(target, other) && ((other, chosen) = (chosen, other))
    end
    return Response(Float64[isequal(v, chosen) for v in y], (other, chosen))
end
