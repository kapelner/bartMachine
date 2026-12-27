using BartMachine
ref = ARGS[1]
rows(f) = [split(l, ","; keepempty = true) for l in readlines(joinpath(ref, f))[2:end]]
num(v) = isempty(v) ? missing : parse(Float64, v)
d = rows("data.csv")
X = (x1 = [num(r[1]) for r in d], x2 = [num(r[2]) for r in d], group = [isempty(r[3]) ? missing : String(r[3]) for r in d])
want = [parse(Float64, r[1]) for r in rows("predictions.csv")]
got = predict(read(joinpath(ref, "model.bart"), BartModel), X)
println("equal: ", got == want, ", ", length(got), " rows")
exit(got == want ? 0 : 1)
