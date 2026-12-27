# Runs the code of the vignette (docs/src/vignette.md) without building the manual: the `@setup` and `@example` blocks, in order, in one module,
# as Documenter does. The blocks compare every number they print with R's (bindings/vignette/r_outputs.txt) and throw if one differs.
#
#   julia --project=docs docs/run_vignette.jl [last line of R's vignette to run up to]
#
# Prints each block's output. makedocs runs the same blocks; this is for checking the numbers without it.
using BartMachine

const PAGE = joinpath(@__DIR__, "src", "vignette.md")
const LAST = isempty(ARGS) ? typemax(Int) : parse(Int, ARGS[1])

blocks = [m.captures[1] for m in eachmatch(r"^```@(?:example|setup) vignette\n(.*?)^```$"ms, read(PAGE, String))]
sandbox = Module(:Vignette)
Core.eval(sandbox, :(using BartMachine))
workdir = mktempdir()
cd(workdir) do
    for (i, code) in enumerate(blocks)
        line = match(r"r_check\((\d+)", code)
        line !== nothing && parse(Int, line.captures[1]) > LAST && break
        println("----- block $i")
        t = @elapsed value = include_string(sandbox, code, "vignette block $i")
        value === nothing || (show(stdout, MIME"text/plain"(), value); println())
        println("      ($(round(t; digits = 1)) s)")
    end
end
println("all blocks ran; figures in $workdir")
