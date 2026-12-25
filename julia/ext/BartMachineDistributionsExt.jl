"""
What a `BartRegressor` of MLJ predicts: the posterior predictive distributions, as mixtures of Distributions.jl. MLJBase loads Distributions, so this is there in every session with
MLJ, while `using BartMachine` alone does not load it.
"""
module BartMachineDistributionsExt

using BartMachine: BartMachine
using Distributions: Categorical, MixtureModel, Normal

function BartMachine.predictive_distributions(means::Matrix{Float64}, sds::Vector{Float64})
    draws = Categorical(fill(1 / length(sds), length(sds)))  # one for all rows
    return [MixtureModel(Normal.(view(means, i, :), sds), draws) for i in axes(means, 1)]
end

end
