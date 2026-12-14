# AWARE 2.0 Stochastic CF rescaling factors (only for the Pareto sensitivity test,
# "Scripts/Optimization/06-WaterAwareSensitivity.jl", tasks 11-20)
# The stochastic draws use the arithmetic mean of monthly CFs, while the baseline
# uses the demand-weighted annual_unspecified CF. Per basin, the factor
# aware_cf / median(draws) makes the median of the rescaled draws equal the baseline CF.
# The model clips rescaled CFs to the AWARE range [0.1, 100].
# Reads:  Parameters/Deposit.csv, Parameters/AWARE_Stochastic_CFs/draw_XXXX.csv
# Writes: Parameters/AWARE_Stochastic_Rescale.csv
# PBH Nov 2026

source("Scripts/00-Libraries.R", encoding = "UTF-8")

N_DRAWS <- 5000

# Baseline CF per deposit basin (annual_unspecified, from "03-AWARE.R")
basin_cf <- read_csv("Parameters/Deposit.csv", show_col_types = FALSE) |>
  distinct(Basin_ID, aware_cf)

# Read all draws, deposit basins only -------------------
draws <- rbindlist(lapply(0:(N_DRAWS - 1), function(d) {
  x <- fread(sprintf("Parameters/AWARE_Stochastic_CFs/draw_%04d.csv", d))
  x[Basin_ID %in% basin_cf$Basin_ID]
}))

# Rescaling factor per basin -------------------
rescale <- draws[, .(aware_cf_stoch_median = median(aware_cf)), by = Basin_ID] |>
  as_tibble() |>
  left_join(basin_cf, by = "Basin_ID") |>
  mutate(rescale_factor = aware_cf / aware_cf_stoch_median)

summary(rescale$rescale_factor)

write.csv(rescale, "Parameters/AWARE_Stochastic_Rescale.csv", row.names = FALSE)

# EoF
