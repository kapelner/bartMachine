# Builds the manual: julia --project=docs -e 'using Pkg; Pkg.instantiate()' && julia --project=docs docs/make.jl
# The examples of the guide run while it is built, so what the pages show is what the code gives.
using Documenter, BartMachine

# The vignette (src/vignette.md) includes the parts of bindings/vignette/theory.md that do not depend on the language: the overview of BART, up to
# the paragraph that begins R's section on the package, and the appendix. They are copied here, between the markers, so that they are never edited by hand.
function fill_theory(page)
    theory = read(joinpath(pkgdir(BartMachine), "..", "bindings", "vignette", "theory.md"), String)
    appendix = findfirst("\n# Sampling to Modify Tree Structure", theory)
    overview = theory[findfirst("# Overview of BART", theory)[1]:appendix[1]]
    overview = overview[1:something(findfirst("\nThe package **bartMachine** provides", overview), (lastindex(overview),))[1]]
    parts = Dict("overview" => strip(overview), "appendix" => strip(theory[appendix[1]:end]))
    text = read(page, String)
    filled = replace(text, r"(<!-- theory.md: (\w+) .*?-->\n).*?(<!-- end of theory.md -->)"s => s -> begin
        m = match(r"(<!-- theory.md: (\w+) .*?-->\n).*?(<!-- end of theory.md -->)"s, s)
        m[1] * parts[m[2]] * "\n" * m[3]
    end)
    filled == text || write(page, filled)
end
fill_theory(joinpath(@__DIR__, "src", "vignette.md"))

makedocs(;
    sitename = "BartMachine.jl",
    modules = [BartMachine],
    authors = "Adam Kapelner",
    pages = ["Home" => "index.md", "Guide" => "guide.md", "Plots" => "plots.md", "MLJ" => "mlj.md", "Vignette" => "vignette.md", "Reference" => "reference.md"],
    # the reference and the vignette are one page each, which are longer than Documenter's default limits (200 KiB, and a warning from 100)
    format = Documenter.HTML(; prettyurls = get(ENV, "CI", "false") == "true", edit_link = nothing, repolink = "https://github.com/kapelner/bartMachine",
        size_threshold = 900 * 1024, size_threshold_warn = 700 * 1024),
    remotes = nothing,
    checkdocs = :exports,
    warnonly = false,
)

# Deploying (.github/workflows/julia-docs.yml): into the folder julia/ of the gh-pages branch, beside the R package's site; dev/ from master,
# stable/ and vX.Y.Z/ from TagBot's tags BartMachine-vX.Y.Z. Outside GitHub Actions, or without the key DOCUMENTER_KEY, it does nothing.
deploydocs(;
    repo = "github.com/kapelner/bartMachine.git",
    dirname = "julia",
    devbranch = "master",
    tag_prefix = "BartMachine-",
    push_preview = false,
)
