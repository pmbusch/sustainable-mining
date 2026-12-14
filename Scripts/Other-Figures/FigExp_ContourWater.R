# Exploratory contour figure: change in stress-weighted water use (%) relative to NZE at 0% cost
# increase without desalination, by allowed cost increase (x) and (a) cumulative metal demand or
# (b) desalination cost (y). Contours are linear interpolations between model runs.
# Reads: Results/Optimization/DemandScenario/*/*_Metrics.csv, Results/Optimization/DesCostScenario/NZE/FI100/*/*_Metrics.csv,
#   Parameters/IEA_Demand.csv
# Writes: Figures/Test_FigurePanels/FigExp_ContourWater.png/.svg and FigExp_ContourWater_Runs.csv
# PBH Dec 2026

source("Scripts/00-Libraries.R", encoding = "UTF-8")
library(patchwork)
source("Scripts/00a-Common Variables.R", encoding = "UTF-8")

# LOAD -------------------

## Demand runs -------------------
runs <- list.files("Results/Optimization/DemandScenario", pattern = "Metrics.*", recursive = TRUE, full.names = TRUE)
obj_dem <- do.call(
  rbind,
  lapply(runs, function(folder_path) {
    transform(read.csv(folder_path), file_name = basename(folder_path), Scenario = basename(dirname(folder_path)))
  })
)

## Desalination cost runs (NZE) -------------------
runs <- list.files("Results/Optimization/DesCostScenario/NZE/FI100", pattern = "Metrics.*", recursive = TRUE, full.names = TRUE)
obj_des <- do.call(
  rbind,
  lapply(runs, function(folder_path) {
    transform(read.csv(folder_path), file_name = basename(folder_path), Scenario = basename(dirname(folder_path)))
  })
)

# Cumulative 2025-2050 metal demand (Cu + Ni + Co + Li, Mt) per demand scenario
demand_mt <- read.csv("Parameters/IEA_Demand.csv") |>
  group_by(Scenario) |>
  reframe(demand_Mt = sum(Copper + Nickel + Cobalt + Lithium) / 1e3) |>
  ungroup()

# RUN POINTS -------------------

# Allowed cost increase (%) from file name; no-water-constraint runs dropped
df_runs <- rbind(mutate(obj_dem, panel = "Demand"), mutate(obj_des, panel = "Desalination")) |>
  filter(Parameter == "Water impact") |>
  mutate(
    cost_increase = case_when(
      str_detect(file_name, "Base") ~ 0,
      str_detect(file_name, "Eps00") ~ 0.5,
      str_detect(file_name, "Eps01") ~ 1,
      str_detect(file_name, "Eps02") ~ 2,
      str_detect(file_name, "Eps03") ~ 3,
      str_detect(file_name, "Eps04") ~ 4,
      str_detect(file_name, "Eps05") ~ 5,
      str_detect(file_name, "Eps06") ~ 6,
      str_detect(file_name, "Eps08") ~ 8,
      str_detect(file_name, "Eps10") ~ 10,
      str_detect(file_name, "Eps12") ~ 12,
      str_detect(file_name, "Eps15") ~ 15,
      str_detect(file_name, "Eps20") ~ 20,
      str_detect(file_name, "Eps25") ~ 25
    )
  ) |>
  filter(!is.na(cost_increase)) |>
  dplyr::select(panel, Scenario, cost_increase, water_impact = Value)

# Fixed reference: NZE, 0% cost increase, no desalination
water_ref <- df_runs |> filter(panel == "Demand", Scenario == "NZE", cost_increase == 0) |> pull(water_impact)

# Desalination cost ($/m3) from folder name; NZE demand runs added as "No desalination" at $25/m3 (as Figure 2)
df_runs <- df_runs |>
  left_join(demand_mt, by = "Scenario") |>
  mutate(
    desCost = case_when(
      Scenario == "DC025" ~ 0.25,
      Scenario == "DC05" ~ 0.5,
      Scenario == "DC1" ~ 1,
      Scenario == "DC15" ~ 1.5,
      Scenario == "DC2" ~ 2,
      Scenario == "DC25" ~ 2.5,
      Scenario == "DC5" ~ 5,
      Scenario == "DC10" ~ 10
    ),
    water_change = (water_impact - water_ref) / water_ref * 100
  )
df_runs <- rbind(
  df_runs,
  df_runs |> filter(panel == "Demand", Scenario == "NZE") |> mutate(panel = "Desalination", desCost = 25)
)
table(df_runs$panel, df_runs$Scenario)
range(df_runs$water_change)

write.csv(df_runs, "Figures/Test_FigurePanels/FigExp_ContourWater_Runs.csv", row.names = FALSE)

# INTERPOLATION -------------------

# Runs sit on a grid (cost increase x scenario): linear interpolation along cost increase within
# each scenario, then along the y axis at each cost-increase value. No extrapolation.
x_grid <- seq(0, 25, length.out = 200)

## Panel a: cumulative metal demand -------------------
y_grid_a <- seq(min(df_runs$demand_Mt[df_runs$panel == "Demand"]), max(df_runs$demand_Mt[df_runs$panel == "Demand"]), length.out = 200)
grid_a <- df_runs |>
  filter(panel == "Demand") |>
  group_by(Scenario, demand_Mt) |>
  reframe(x = x_grid, z = approx(cost_increase, water_change, xout = x_grid)$y) |>
  group_by(x) |>
  reframe(y = y_grid_a, z = approx(demand_Mt, z, xout = y_grid_a, ties = mean)$y) |>
  ungroup()

## Panel b: desalination cost, interpolated on log10 scale -------------------
y_grid_b <- seq(log10(0.25), log10(25), length.out = 200)
grid_b <- df_runs |>
  filter(panel == "Desalination") |>
  group_by(desCost) |>
  reframe(x = x_grid, z = approx(cost_increase, water_change, xout = x_grid)$y) |>
  group_by(x) |>
  reframe(y = 10^y_grid_b, z = approx(log10(desCost), z, xout = y_grid_b)$y) |>
  ungroup()
sum(is.na(grid_a$z))
sum(is.na(grid_b$z))

# Shared contour levels every 10%
z_breaks <- seq(floor(min(df_runs$water_change) / 10) * 10, ceiling(max(df_runs$water_change) / 10) * 10, 10)
# Darker = larger decrease
fill_cols <- rev(colorRampPalette(RColorBrewer::brewer.pal(9, "YlGnBu")[2:8])(length(z_breaks) - 1))
nze_demand <- demand_mt |> filter(Scenario == "NZE") |> pull(demand_Mt)
scen_lines <- demand_mt |> filter(Scenario %in% c("SPS", "APS", "NZE"))

# Legend: stepped colorbar labeled at band boundaries, a number on every other step
z_labels <- if_else(z_breaks %% 20 == 0, paste0(z_breaks, "%"), "") |> str_replace_all("-", "–")
nze_ref <- tibble(x = 0, y = nze_demand)

# FIGURE -------------------

p_a <- ggplot(grid_a, aes(x, y, z = z)) +
  geom_contour_filled(aes(fill = after_stat(level_mid)), breaks = z_breaks, colour = NA) +
  geomtextpath::geom_textcontour(
    aes(label = after_stat(str_replace(paste0(level, "%"), "-", "\u2212"))),
    breaks = z_breaks, size = 7 / ggplot2::.pt, linewidth = 0.25, colour = "black"
  ) +
  # IEA demand scenarios
  geom_hline(data = scen_lines, aes(yintercept = demand_Mt), linetype = "dashed", colour = "grey40", linewidth = 0.3) +
  geom_text(data = scen_lines, aes(x = 24.5, y = demand_Mt, label = Scenario), inherit.aes = FALSE, hjust = 1, vjust = -0.4, size = 7 / ggplot2::.pt, colour = "grey30") +
  # Least-cost solution (NZE, 0% cost increase), star as in Figure 2
  geom_text(data = nze_ref, aes(x, y, label = "★"), inherit.aes = FALSE, colour = "#666666", size = 4.5) +
  annotate("text", x = -0.6, y = nze_demand, label = "Least\ncost", hjust = 1, vjust = 0.5, lineheight = 0.9, size = 7 / ggplot2::.pt, colour = "#666666") +
  scale_fill_stepsn(colours = fill_cols, breaks = z_breaks, labels = z_labels, limits = range(z_breaks),
                    name = "Change in stress-\nweighted water use", guide = guide_coloursteps(
                      barheight = unit(5, "cm"), barwidth = unit(0.3, "cm"),
                      theme = theme(legend.frame = element_rect(colour = "black", linewidth = 0.3),
                                    legend.ticks = element_line(colour = "black", linewidth = 0.3),
                                    legend.ticks.length = unit(0.08, "cm"))
                    )) +
  scale_x_continuous(breaks = seq(0, 25, 5), expand = c(0, 0)) +
  scale_y_continuous(labels = scales::comma, expand = c(0, 0)) +
  coord_cartesian(xlim = c(0, 25), clip = "off") +
  labs(x = "Allowed cost increase (%)", y = "Cumulative metal demand, 2025–2050 (Mt)", tag = "a")

p_b <- ggplot(grid_b, aes(x, y, z = z)) +
  geom_contour_filled(aes(fill = after_stat(level_mid)), breaks = z_breaks, colour = NA) +
  geomtextpath::geom_textcontour(
    aes(label = after_stat(str_replace(paste0(level, "%"), "-", "\u2212"))),
    breaks = z_breaks, size = 7 / ggplot2::.pt, linewidth = 0.25, colour = "black"
  ) +
  # Least-cost solution (NZE, 0% cost increase, no desalination)
  geom_text(data = tibble(x = 0, y = 25), aes(x, y, label = "★"), inherit.aes = FALSE, colour = "#666666", size = 4.5) +
  annotate("text", x = 0.8, y = 25, label = "Least cost", hjust = 0, vjust = -0.6, size = 7 / ggplot2::.pt, colour = "#666666") +
  scale_fill_stepsn(colours = fill_cols, breaks = z_breaks, labels = z_labels, limits = range(z_breaks),
                    name = "Change in stress-\nweighted water use", guide = "none") +
  scale_x_continuous(breaks = seq(0, 25, 5), expand = c(0, 0)) +
  scale_y_log10(
    limits = c(0.25, 25),
    breaks = c(0.25, 0.5, 1, 2.5, 5, 10, 25),
    labels = c("$0.25", "$0.5", "$1", "$2.5", "$5", "$10", "None"),
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  labs(x = "Allowed cost increase (%)", y = "Desalination cost ($/m³)", tag = "b")

p_a + p_b +
  plot_layout(guides = "collect") &
  theme_pb("wide") &
  theme(
    axis.text = element_text(size = 7),
    axis.title = element_text(size = 7),
    legend.text = element_text(size = 7),
    legend.title = element_text(size = 7),
    legend.position = "right",
    axis.text.y = element_text(margin = margin(r = 6))
  )

ggsave("Figures/Test_FigurePanels/FigExp_ContourWater.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 18, height = 8)
ggsave("Figures/Test_FigurePanels/FigExp_ContourWater.svg", ggplot2::last_plot(), units = "cm", width = 18, height = 8)
group_svg_layers("Figures/Test_FigurePanels/FigExp_ContourWater.svg")

# EoF
