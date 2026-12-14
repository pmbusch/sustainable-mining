# ============================================================
# Figure 2 - Current: 2025 Baseline and IEA NZE Projection
#
# Part 1: Estimate 2025 total production, cost, and water
#         impact from active deposits (cap2025 > 0).
# Part 2: Apply 2025 unit rates to the IEA NZE demand
#         trajectory and compute cumulative discounted cost
#         and water.
#
# Key assumptions:
#   - CAPEX amortized uniformly over 15 years
#   - 2025 unit rates ($/t, m3/t) held constant for projection
#   - Cu/Ni/Co costs allocated via share_NiCoCu (≥50% floor for
#     mines with Cu/Ni/Co production); Li allocated separately
#     from residual share — not through the floor mechanism
#   - 7% discount rate applied to NZE cumulative projection
#
# !! DIFFERENCES vs. OPTIMIZATION MODEL (Figure2_PrepareData.R):
#   1. CAPEX timing: model incurs CAPEX_opening only in the year
#      mine_opened=1; here it is uniformly amortized from 2025.
#   2. CAPEX end-of-life adjustment: model reduces CAPEX for
#      mines nearing resource depletion (CAPEX_opening_adj).
#      This script uses the full CAPEX_opening value.
#   3. Extraction vs. capacity: model uses optimally determined
#      ktons_extracted which can be < cap2025. Here full capacity
#      is assumed, so costs and water may be overestimated.
#   4. Revenue-share design: original model splits all costs
#      (incl. Li) via 4-mineral revenue shares after applying
#      share_NiCoCu. This script separates Li allocation.
#   5. NZE projection assumes fixed 2025 technology and capacity
#      mix; model allows new mine openings and expansions.
#
# PBH May 2026
# ============================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")

# ============================================================
# 00. PARAMETERS ----------------------------------------------
# ============================================================

AMORT_YEARS <- 15 # CAPEX amortization period (years)
DISCOUNT_RATE <- 0.07 # discount rate for NZE projection

# ============================================================
# 01. LOAD DATA -----------------------------------------------
# ============================================================

deposit <- read.csv("Parameters/Deposit.csv")
demand <- read.csv("Parameters/IEA_Demand.csv")
prices <- read.csv("Parameters/MineralPrices.csv")

# ============================================================
# 02. PREPARE DEPOSIT DATA ------------------------------------
# ============================================================

# Keep only deposits with active production in 2025
deposit2025 <- deposit |>
  filter(cap2025 > 0) |>
  select(
    ID,
    Name,
    country,
    cap2025,
    grade_resource_Copper,
    grade_resource_Nickel,
    grade_resource_Cobalt,
    grade_resource_Lithium,
    recovery_rate_Copper,
    recovery_rate_Nickel,
    recovery_rate_Cobalt,
    recovery_rate_Lithium,
    OPEX_ore,
    CAPEX_opening,
    CAPEX_exp,
    share_NiCoCu,
    water_footprint
  )

# Prices for Cu/Ni/Co revenue-share allocation within the NiCoCu pool
price_cu <- prices[prices$Mineral == "Copper", ]$price_avg
price_ni <- prices[prices$Mineral == "Nickel", ]$price_avg
price_co <- prices[prices$Mineral == "Cobalt", ]$price_avg

# Cu/Ni/Co revenue shares: proportion of NiCoCu pool going to each metal.
# share_NiCoCu (pre-computed in deposit data) already captures the 50% floor
# and accounts for gold/silver/other co-products — used directly as-is.
# Lithium is a fully separate system: never enters this calculation.
deposit2025 <- deposit2025 |>
  mutate(
    rev_cu = grade_resource_Copper * recovery_rate_Copper / 100 * price_cu,
    rev_ni = grade_resource_Nickel * recovery_rate_Nickel / 100 * price_ni,
    rev_co = grade_resource_Cobalt * recovery_rate_Cobalt / 100 * price_co,
    rev_NiCoCu = rev_cu + rev_ni + rev_co,
    # scaled by share_NiCoCu: each share is each metal's fraction of total mine cost
    share_cu = if_else(rev_NiCoCu > 0, rev_cu / rev_NiCoCu * share_NiCoCu, 0),
    share_ni = if_else(rev_NiCoCu > 0, rev_ni / rev_NiCoCu * share_NiCoCu, 0),
    share_co = if_else(rev_NiCoCu > 0, rev_co / rev_NiCoCu * share_NiCoCu, 0)
  )

# ============================================================
# 03. CALCULATE 2025 METRICS PER DEPOSIT ----------------------
# ============================================================

# Unit reference:
#   cap2025          [t/yr]      ore throughput
#   OPEX_ore         [$/t ore]
#   CAPEX_opening    [M$]        total opening capex
#   CAPEX_exp        [k$/ktpa]   expansion capex per ktpa capacity
#   water_footprint  [m3/t ore]
#
# Derived units:
#   prod_*           [Mt/yr]
#   water_total      [B m3/yr]
#   cost_*_M         [M$/yr]

# First pass: production and physical totals
deposit2025 <- deposit2025 |>
  mutate(
    # Mineral production (Mt/yr)
    prod_Cu = cap2025 / 1e6 * grade_resource_Copper * recovery_rate_Copper / 100,
    prod_Ni = cap2025 / 1e6 * grade_resource_Nickel * recovery_rate_Nickel / 100,
    prod_Co = cap2025 / 1e6 * grade_resource_Cobalt * recovery_rate_Cobalt / 100,
    prod_Li = cap2025 / 1e6 * grade_resource_Lithium * recovery_rate_Lithium / 100,

    # Water impact (B m3/yr): cap2025 [t] × water_footprint [m3/t] / 1e9
    water_total = cap2025 * water_footprint / 1e9
  )

# Second pass: costs and allocation
deposit2025 <- deposit2025 |>
  mutate(
    # --- Annual costs (M$/yr) ---
    # OPEX: cap2025 [t] × OPEX_ore [$/t] / 1e6 = M$
    opex_M = cap2025 * OPEX_ore / 1e6,
    # CAPEX_opening [M$] amortized
    capex_open_M = CAPEX_opening / AMORT_YEARS,
    # CAPEX_exp [k$/ktpa]: (cap2025/1000) ktpa × (CAPEX_exp/1000) M$/ktpa / AMORT_YEARS
    capex_exp_M = cap2025 * CAPEX_exp / 1e6 / AMORT_YEARS,
    cost_total_M = opex_M + capex_open_M + capex_exp_M,

    # share_cu/ni/co already incorporate share_NiCoCu — apply directly
    cost_cu_M = cost_total_M * share_cu,
    cost_ni_M = cost_total_M * share_ni,
    cost_co_M = cost_total_M * share_co,

    # Li: separate system — 100% of mine cost and water to Li deposits
    cost_li_M = if_else(grade_resource_Lithium > 0, cost_total_M, 0),

    # Water: same shares as cost
    water_cu = water_total * share_cu,
    water_ni = water_total * share_ni,
    water_co = water_total * share_co,
    water_li = if_else(grade_resource_Lithium > 0, water_total, 0)
  )

# ============================================================
# 04. 2025 AGGREGATE TOTALS -----------------------------------
# ============================================================

totals_2025 <- deposit2025 |>
  summarise(
    n_mines = n(),
    prod_Cu_t = sum(prod_Cu, na.rm = TRUE) * 1e6, # tonnes
    prod_Ni_t = sum(prod_Ni, na.rm = TRUE) * 1e6,
    prod_Co_t = sum(prod_Co, na.rm = TRUE) * 1e6,
    prod_Li_t = sum(prod_Li, na.rm = TRUE) * 1e6,
    water_B_m3 = sum(water_total, na.rm = TRUE), # billion m3
    cost_B_USD = sum(cost_cu_M + cost_ni_M + cost_co_M + cost_li_M, na.rm = TRUE) / 1e3 # billion USD
  )

cat("\n=== 2025 TOTALS ===\n")
print(totals_2025)

# ============================================================
# 05. COST AND WATER PER TON BY MINERAL -----------------------
# ============================================================

mineral_agg <- deposit2025 |>
  summarise(
    Cu_prod_Mt = sum(prod_Cu, na.rm = TRUE), # Mt/yr
    Ni_prod_Mt = sum(prod_Ni, na.rm = TRUE),
    Co_prod_Mt = sum(prod_Co, na.rm = TRUE),
    Li_prod_Mt = sum(prod_Li, na.rm = TRUE),
    Cu_cost_M = sum(cost_cu_M, na.rm = TRUE), # M$/yr
    Ni_cost_M = sum(cost_ni_M, na.rm = TRUE),
    Co_cost_M = sum(cost_co_M, na.rm = TRUE),
    Li_cost_M = sum(cost_li_M, na.rm = TRUE),
    Cu_water_B = sum(water_cu, na.rm = TRUE), # B m3/yr
    Ni_water_B = sum(water_ni, na.rm = TRUE),
    Co_water_B = sum(water_co, na.rm = TRUE),
    Li_water_B = sum(water_li, na.rm = TRUE)
  )

# Unit conversions:
#   M$/yr ÷ Mt/yr  = M$/Mt  = 1e6$/1e6t  = $/t      (cost_per_ton, no scaling)
#   B m3/yr ÷ Mt/yr = B/Mt  = 1e9m3/1e6t = 1e3 m3/t (multiply by 1e3)
unit_rates <- tibble(
  Mineral = c("Copper", "Nickel", "Cobalt", "Lithium"),
  prod_2025_t = c(mineral_agg$Cu_prod_Mt, mineral_agg$Ni_prod_Mt, mineral_agg$Co_prod_Mt, mineral_agg$Li_prod_Mt) * 1e6,
  cost_per_ton_USD = c(
    mineral_agg$Cu_cost_M / mineral_agg$Cu_prod_Mt,
    mineral_agg$Ni_cost_M / mineral_agg$Ni_prod_Mt,
    mineral_agg$Co_cost_M / mineral_agg$Co_prod_Mt,
    mineral_agg$Li_cost_M / mineral_agg$Li_prod_Mt
  ),
  water_per_ton_m3 = c(
    mineral_agg$Cu_water_B / mineral_agg$Cu_prod_Mt,
    mineral_agg$Ni_water_B / mineral_agg$Ni_prod_Mt,
    mineral_agg$Co_water_B / mineral_agg$Co_prod_Mt,
    mineral_agg$Li_water_B / mineral_agg$Li_prod_Mt
  ) *
    1e3
)

cat("\n=== 2025 UNIT RATES BY MINERAL ===\n")
print(unit_rates)

# ============================================================
# 06. IEA NZE DEMAND PROJECTION - CUMULATIVE COST AND WATER --
# ============================================================

# Demand columns in kilo-tonnes (kt) per year
nze <- demand |> filter(Scenario == "NZE") |> dplyr::select(Year, Copper, Nickel, Cobalt, Lithium)

rate <- setNames(unit_rates$cost_per_ton_USD, unit_rates$Mineral) # $/t
wate <- setNames(unit_rates$water_per_ton_m3, unit_rates$Mineral) # m3/t

# Annual cost and water, discounted to 2025:
#   demand [kt] × 1000 [t/kt] × rate [$/t] / (1+r)^(t-2025) / 1e12 = T$
nze <- nze |>
  mutate(
    disc = 1 / (1 + DISCOUNT_RATE)^(Year - 2025),

    cost_Cu_T = Copper * 1000 * rate["Copper"] / 1e12 * disc,
    cost_Ni_T = Nickel * 1000 * rate["Nickel"] / 1e12 * disc,
    cost_Co_T = Cobalt * 1000 * rate["Cobalt"] / 1e12 * disc,
    cost_Li_T = Lithium * 1000 * rate["Lithium"] / 1e12 * disc,
    cost_total_T = cost_Cu_T + cost_Ni_T + cost_Co_T + cost_Li_T,

    water_Cu_T = Copper * 1000 * wate["Copper"] / 1e12,
    water_Ni_T = Nickel * 1000 * wate["Nickel"] / 1e12,
    water_Co_T = Cobalt * 1000 * wate["Cobalt"] / 1e12,
    water_Li_T = Lithium * 1000 * wate["Lithium"] / 1e12,
    water_total_T = water_Cu_T + water_Ni_T + water_Co_T + water_Li_T
  )

# Cumulative discounted totals across all NZE years
nze_cumulative <- nze |>
  summarise(
    year_min = min(Year),
    year_max = max(Year),
    cum_cost_T_USD = sum(cost_total_T), # trillion USD
    cum_water_T_m3 = sum(water_total_T), # trillion m3
    cum_cost_Cu_T = sum(cost_Cu_T),
    cum_cost_Ni_T = sum(cost_Ni_T),
    cum_cost_Co_T = sum(cost_Co_T),
    cum_cost_Li_T = sum(cost_Li_T),
    cum_water_Cu_T = sum(water_Cu_T),
    cum_water_Ni_T = sum(water_Ni_T),
    cum_water_Co_T = sum(water_Co_T),
    cum_water_Li_T = sum(water_Li_T)
  )

cat("\n=== IEA NZE CUMULATIVE PROJECTION (7% discount rate) ===\n")
print(nze_cumulative)

# ============================================================
# 07. SAVE RESULTS --------------------------------------------
# ============================================================

write.csv(totals_2025, "Results/Processed/current2025_totals.csv", row.names = FALSE)
write.csv(unit_rates, "Results/Processed/current2025_unit_rates.csv", row.names = FALSE)
write.csv(nze, "Results/Processed/nze_projection_annual.csv", row.names = FALSE)
write.csv(nze_cumulative, "Results/Processed/nze_projection_cumulative.csv", row.names = FALSE)

# EoF
