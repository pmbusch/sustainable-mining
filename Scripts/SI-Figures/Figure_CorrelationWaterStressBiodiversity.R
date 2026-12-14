# Correlation between Water Stress and Fish Biodiversity Index (basin level)
# Purpose: Scatter of basin water stress (%) vs. fish biodiversity index
# (0-100, raw values). Fish index axis is log-scaled and reversed (high
# values near the origin, low values further out) to pull apart the
# zero-heavy mass of low-biodiversity basins that otherwise overplot.
# PBH Sep 2026

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/00a-Common Variables.R", encoding = "UTF-8")

# Load deposit data ----
deposits <- read_csv("Parameters/Deposit.csv")

# Calculate water stress ----
# Stress = water demand / (demand + available water)
deposits <- deposits |>
  mutate(gross_available = aware_available + aware_demand) |>
  mutate(water_stress = if_else(gross_available <= 0, 1, aware_demand / gross_available)) |>
  mutate(water_stress = if_else(aware_demand < 0, 0, water_stress)) |>
  mutate(water_stress = pmin(water_stress, 1)) |> # cap at 100%
  mutate(water_stress = water_stress * 100) # to percentage

# Basin-level data (one point per basin) ----
basin_data <- deposits |>
  filter(!is.na(water_stress), !is.na(fish_index)) |>
  group_by(Basin_ID) |>
  summarise(water_stress = first(water_stress), fish_index = first(fish_index), .groups = "drop")
nrow(basin_data) # number of basins

# R2 of water stress vs. log1p(fish index) (matches the log y-axis below) ----
r2 <- cor(basin_data$water_stress, log1p(basin_data$fish_index), use = "complete.obs")^2
r2_label <- paste0("R^2 == ", sprintf("%.2f", r2))

# Plot ----
# Reversed log1p scale: high fish-index values near the axis origin, low
# (zero-heavy) values spread out further away.
y_trans <- scales::compose_trans(scales::log1p_trans(), scales::reverse_trans())

ggplot(basin_data, aes(water_stress, fish_index)) +
  geom_point(shape = 21, fill = "#3288bd", color = "black", alpha = 0.15, size = 1.4, stroke = 0.1) +
  annotate(
    "text",
    x = 2,
    y = 1,
    label = r2_label,
    parse = TRUE,
    hjust = 0,
    vjust = 1,
    fontface = "bold",
    size = 8 * 5 / 14 * 0.8,
    color = "#222222"
  ) +
  scale_x_continuous(labels = ~ paste0(., "%"), limits = c(0, 100), expand = c(0, 0)) +
  scale_y_continuous(trans = y_trans, breaks = c(0, 1, 5, 10, 25, 50, 100), expand = c(0, 0)) +
  labs(x = "Basin water stress", y = "Fish biodiversity index (log scale, reversed)") +
  theme_pb_large()

# Save plot ----
# fmt: skip
ggsave("Figures/ExtData-Figures/correlation-waterStress-Biodiversity.png", ggplot2::last_plot(), units = 'cm', dpi = 600, width = 8.7, height = 8.7)
# fmt: skip
ggsave("Figures/ExtData-Figures/correlation-waterStress-Biodiversity.svg", ggplot2::last_plot(), units = 'cm', dpi = 600, width = 8.7, height = 8.7)
group_svg_layers("Figures/ExtData-Figures/correlation-waterStress-Biodiversity.svg")

# EoF
