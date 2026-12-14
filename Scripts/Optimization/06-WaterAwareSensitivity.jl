# Sensitivity of the NZE Pareto curve to water use per ton of ore and AWARE CFs
# One input changed at a time, all else at Parameters/Deposit.csv baseline.
# Full epsilon set (fast_solve = false), same as Figure 2a.
# Called with one argument (SLURM array task ID):
#   0      -> water block: water_low / water / water_high  (3 runs)
#   1..10  -> AWARE block: 10 ensemble draws per task      (100 runs total)
#   11..20 -> same AWARE draws, rescaled per basin so the draw median equals
#             the baseline aware_cf, clipped to [0.1, 100]   (100 runs total)
# Reads:  Parameters/Deposit.csv, Parameters/IEA_Demand.csv,
#         Parameters/AWARE_Stochastic_CFs/draw_XXXX.csv
#         Parameters/AWARE_Stochastic_Rescale.csv (from "Scripts/Inputs-Water/04b-AWARE_Stochastic_Rescale.R")
# Writes: Results/Optimization/WaterIntensity/NZE/{Low,Central,High}
#         Results/Optimization/AwareDraws/NZE/draw_XXXX
#         Results/Optimization/AwareDrawsRescaled/NZE/draw_XXXX
#         Parameters/AWARE_SA_draws.csv (list of AWARE draws used)
# PBH Nov 2026

using CSV
using DataFrames
using JuMP
using Gurobi
using LinearAlgebra
using Random

# Cap Gurobi threads (Optimization_Multi.jl uses GRB_ENV)
const GRB_ENV = Gurobi.Env()
GRBsetintparam(GRB_ENV, "Threads", 4)

include("Optimization_Multi.jl")

# Configuration -------------------
N_DRAWS = 100
DRAWS_PER_TASK = 10
SEED_DRAWS = 27112026

task_id = parse(Int, ARGS[1])
println("Task $task_id")

# Load data
depositAll = DataFrame(CSV.File("Parameters/Deposit.csv"))
demandAll = DataFrame(CSV.File("Parameters/IEA_Demand.csv"))
demand_nze = filter(row -> row.Scenario == "NZE", demandAll)

# load_aware_draw() lives here (it also loads samples.csv, not used here)
include("LoadSampleFunction.jl")

# AWARE draw list: same seed in every task, so all tasks share the same 100 draws
aware_draws = sort(randperm(MersenneTwister(SEED_DRAWS), 5000)[1:N_DRAWS] .- 1)

# Water block -------------------
if task_id == 0
    CSV.write("Parameters/AWARE_SA_draws.csv", DataFrame(aware_draw=aware_draws))

    for (case, col) in [("Low", :water_low), ("Central", :water), ("High", :water_high)]
        println("\n  Water case $case starting...")
        deposit = copy(depositAll)
        deposit[!, :water] = deposit[!, col]
        deposit[!, :water_footprint] = deposit[!, :aware_cf] .* deposit[!, :water]
        runOptimization(demand_nze, deposit, "WaterIntensity/NZE/$case")
    end
end

# AWARE block -------------------
if 1 <= task_id <= 10
    id_start = (task_id - 1) * DRAWS_PER_TASK + 1
    id_end = min(task_id * DRAWS_PER_TASK, N_DRAWS)

    for draw in aware_draws[id_start:id_end]
        println("\n  AWARE draw $draw starting...")
        deposit = copy(depositAll)
        cf_map = load_aware_draw(Int(draw))
        deposit[!, :aware_cf] = [cf_map[Int(b)] for b in deposit.Basin_ID]
        deposit[!, :water_footprint] = deposit[!, :aware_cf] .* deposit[!, :water]
        runOptimization(demand_nze, deposit, "AwareDraws/NZE/draw_" * lpad(string(draw), 4, '0'))
    end
end

# AWARE rescaled block -------------------
if 11 <= task_id <= 20
    rescale = CSV.read("Parameters/AWARE_Stochastic_Rescale.csv", DataFrame)
    factor_map = Dict(Int(rescale.Basin_ID[i]) => rescale.rescale_factor[i] for i in 1:nrow(rescale))

    id_start = (task_id - 11) * DRAWS_PER_TASK + 1
    id_end = min((task_id - 10) * DRAWS_PER_TASK, N_DRAWS)

    for draw in aware_draws[id_start:id_end]
        println("\n  AWARE rescaled draw $draw starting...")
        deposit = copy(depositAll)
        cf_map = load_aware_draw(Int(draw))
        deposit[!, :aware_cf] = [clamp(cf_map[Int(b)] * factor_map[Int(b)], 0.1, 100.0) for b in deposit.Basin_ID]
        deposit[!, :water_footprint] = deposit[!, :aware_cf] .* deposit[!, :water]
        runOptimization(demand_nze, deposit, "AwareDrawsRescaled/NZE/draw_" * lpad(string(draw), 4, '0'))
    end
end

println("\nTask $task_id complete.")

# End of File
