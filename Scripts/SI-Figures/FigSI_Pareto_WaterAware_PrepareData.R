# Prepare data for SI Pareto curves under water-intensity and AWARE uncertainty
# Reads Metrics files from "Scripts/Optimization/06-WaterAwareSensitivity.jl" runs
# (NZE demand, one input changed at a time) and the Figure 2a NZE baseline run.
# Reads:  Results/Optimization/WaterIntensity/NZE/*/..._Metrics.csv
#         Results/Optimization/AwareDrawsRescaled/NZE/draw_XXXX/..._Metrics.csv
#         (draws rescaled per basin to the baseline median; raw draws in AwareDraws/ not used)
#         Results/Optimization/DemandScenario/NZE/..._Metrics.csv
# Writes: Results/Processed/Pareto_WaterIntensity.csv
#         Results/Processed/Pareto_AwareDraws.csv (all draws + baseline)
#         Results/Processed/Pareto_AwareDraws_Band.csv (P5, median, P95 cost on a water-impact grid)
# PBH Nov 2026

source("Scripts/00-Libraries.R", encoding = "UTF-8")

# fmt: skip
metric_levels <- c("No Water Constraint","0%","0.5%","1%","2%","3%","4%","5%","6%","8%","10%","12%","15%","20%","25%")

# Read Metrics files -------------------
runs <- c(
  list.files("Results/Optimization/WaterIntensity/NZE", pattern = "Metrics.*", recursive = TRUE, full.names = TRUE),
  list.files("Results/Optimization/AwareDrawsRescaled/NZE", pattern = "Metrics.*", recursive = TRUE, full.names = TRUE),
  list.files("Results/Optimization/DemandScenario/NZE", pattern = "Metrics.*", recursive = TRUE, full.names = TRUE)
)

obj <- do.call(
  rbind,
  lapply(runs, function(folder_path) {
    transform(
      read.csv(folder_path),
      file_name = basename(folder_path),
      case = basename(dirname(folder_path)),
      block = str_extract(folder_path, "WaterIntensity|AwareDrawsRescaled|DemandScenario")
    )
  })
)

# Same file name -> epsilon map as Figure 2a ("Scripts/Figure2_ParetoCurves.R")
obj <- obj |>
  mutate(
    metric = case_when(
      str_detect(file_name, "NoWater") ~ "No Water Constraint",
      str_detect(file_name, "Base") ~ "0%",
      str_detect(file_name, "Eps00") ~ "0.5%",
      str_detect(file_name, "Eps01") ~ "1%",
      str_detect(file_name, "Eps02") ~ "2%",
      str_detect(file_name, "Eps03") ~ "3%",
      str_detect(file_name, "Eps04") ~ "4%",
      str_detect(file_name, "Eps05") ~ "5%",
      str_detect(file_name, "Eps06") ~ "6%",
      str_detect(file_name, "Eps08") ~ "8%",
      str_detect(file_name, "Eps10") ~ "10%",
      str_detect(file_name, "Eps12") ~ "12%",
      str_detect(file_name, "Eps15") ~ "15%",
      str_detect(file_name, "Eps20") ~ "20%",
      str_detect(file_name, "Eps25") ~ "25%"
    ) |>
      factor(levels = metric_levels)
  )

table(obj$block, obj$metric)

df_pareto <- obj |>
  dplyr::select(-Units, -file_name) |>
  pivot_wider(names_from = Parameter, values_from = Value) |>
  mutate(
    Water_cons = Water / 1e3, # billion m3
    Cost = Cost / 1e3, # billion USD (discounted)
    Water_Impact = `Water impact` / 1e3 # billion m3 world-eq
  ) |>
  mutate(`Water impact` = NULL) |>
  filter(metric != "No Water Constraint") |>
  arrange(block, case, metric)

# % water-impact reduction vs each run's own 0% point
df_pareto <- df_pareto |>
  group_by(block, case) |>
  mutate(water_red_pct = (Water_Impact - Water_Impact[metric == "0%"]) / Water_Impact[metric == "0%"] * 100) |>
  ungroup()

# Water intensity block -------------------
df_water <- df_pareto |> filter(block == "WaterIntensity")
write.csv(df_water, "Results/Processed/Pareto_WaterIntensity.csv", row.names = FALSE)

# Check: Central should reproduce the Figure 2a NZE curve
df_water |>
  filter(case == "Central") |>
  dplyr::select(metric, Cost, Water_Impact) |>
  left_join(
    df_pareto |> filter(block == "DemandScenario") |> dplyr::select(metric, Cost_fig2 = Cost, Water_Impact_fig2 = Water_Impact),
    by = "metric"
  ) |>
  mutate(diff_cost = Cost - Cost_fig2, diff_water = Water_Impact - Water_Impact_fig2)

# AWARE block -------------------
df_aware <- df_pareto |>
  filter(block %in% c("AwareDrawsRescaled", "DemandScenario")) |>
  mutate(
    aware_draw = if_else(block == "AwareDrawsRescaled", suppressWarnings(as.numeric(str_remove(case, "draw_"))), NA_real_),
    case = if_else(block == "DemandScenario", "Baseline", case)
  )
write.csv(df_aware, "Results/Processed/Pareto_AwareDraws.csv", row.names = FALSE)

n_draws <- n_distinct(df_aware$aware_draw, na.rm = TRUE)
n_draws

# Band: cost at each epsilon point is the same in every draw (least-cost solution
# does not depend on AWARE), so uncertainty is only in water impact.
# P5, median and P95 of water impact per epsilon point.
df_band <- df_aware |>
  filter(block == "AwareDrawsRescaled") |>
  group_by(metric) |>
  reframe(
    n = n(),
    cost_range = max(Cost) - min(Cost),
    Cost = median(Cost),
    water_p05 = quantile(Water_Impact, 0.05),
    water_median = median(Water_Impact),
    water_p95 = quantile(Water_Impact, 0.95)
  )
df_band # cost_range should be ~0

write.csv(df_band, "Results/Processed/Pareto_AwareDraws_Band.csv", row.names = FALSE)

# EoF
