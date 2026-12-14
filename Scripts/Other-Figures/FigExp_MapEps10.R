# Extended Data Fig. 7 map: change in cumulative ore extraction (a) and change in stress-weighted
# water use (b) between 10% and 0% allowed cost increase, NZE demand, aggregated to AWARE basins.
# Reads: Results/Optimization/DemandScenario/NZE/Base.csv and Water_Eps10.csv, Parameters/Deposit.csv,
#   Inputs/AWARE/AWARE20_Native_CFs_geospatial.kmz
# Writes: Figures/ExtData-Figures/ExtFig7.png/.svg and Figures/Data_Figures/ExtFig_MapEps10_Basin.csv
# PBH Dec 2026

source("Scripts/00-Libraries.R", encoding = "UTF-8")
library(patchwork)
source("Scripts/00a-Common Variables.R", encoding = "UTF-8")

# LOAD -------------------

deposit <- read.csv("Parameters/Deposit.csv") |> dplyr::select(ID, Basin_ID, water_footprint)

opt_0 <- read.csv("Results/Optimization/DemandScenario/NZE/Base.csv") |> mutate(metric = "0%")
opt_10 <- read.csv("Results/Optimization/DemandScenario/NZE/Water_Eps10.csv") |> mutate(metric = "10%")

## AWARE basin polygons (same source as Figure 1) -------------------
unzip("Inputs/AWARE/AWARE20_Native_CFs_geospatial.kmz", exdir = "kmz_unzip")
k <- st_read("kmz_unzip/doc.kml")
cf_map <- st_make_valid(k) |> st_zm() |> st_cast("MULTIPOLYGON")
cf_map$Basin_ID <- as.numeric(str_remove(cf_map$Name, "CFs for Basin_ID "))

# BASIN CHANGES -------------------

# Cumulative 2025-2050 ore (Mt) and stress-weighted water use (billion m3 world-eq) per deposit
# No desalination in the demand runs, so stress-weighted water = ore x water_footprint
dep_tot <- rbind(opt_0, opt_10) |>
  left_join(deposit, by = "ID") |>
  mutate(water = ktons_extracted * water_footprint / 1e6) |>
  group_by(metric, ID, Basin_ID) |>
  reframe(ore = sum(ktons_extracted) / 1e3, water = sum(water)) |>
  ungroup()

# check: total stress-weighted water vs model metrics (Water impact, million m3 world-eq)
dep_tot |> group_by(metric) |> reframe(water = sum(water))
read.csv("Results/Optimization/DemandScenario/NZE/Base_Metrics.csv") |> filter(Parameter == "Water impact")

# Absolute changes per basin: ore (Mt) and stress-weighted water use (billion m3 world-eq)
basin <- dep_tot |>
  filter(!is.na(Basin_ID)) |>
  group_by(metric, Basin_ID) |>
  reframe(ore = sum(ore), water = sum(water)) |>
  ungroup() |>
  pivot_wider(names_from = metric, values_from = c(ore, water), values_fill = 0) |>
  mutate(
    ore_change = `ore_10%` - `ore_0%`,
    water_change = `water_10%` - `water_0%`
  )

# No change set to NA (tolerance of 1 t ore and 1 m3 world-eq to drop solver noise)
basin <- basin |>
  mutate(
    ore_change = if_else(abs(ore_change) > 1e-6, ore_change, NA_real_),
    water_change = if_else(abs(water_change) > 1e-9, water_change, NA_real_)
  )
skimr::skim(basin$ore_change)
skimr::skim(basin$water_change)

write.csv(basin, "Figures/Data_Figures/ExtFig_MapEps10_Basin.csv", row.names = FALSE)

map_basin <- cf_map |>
  dplyr::select(Basin_ID) |>
  inner_join(filter(basin, !is.na(ore_change) | !is.na(water_change)), by = "Basin_ID")

# FIGURE -------------------

map1 <- map_data("world")

# Asymmetric limits from the data, with the Spectral midpoint kept at 0 in pseudo-log space
spectral <- rev(RColorBrewer::brewer.pal(11, "Spectral"))
ore_lim <- range(basin$ore_change, na.rm = TRUE)
tr_ore <- scales::pseudo_log_trans(sigma = 1, base = 10)
mid_ore <- (tr_ore$transform(0) - tr_ore$transform(ore_lim[1])) / diff(tr_ore$transform(ore_lim))
water_lim <- range(basin$water_change, na.rm = TRUE)
tr_water <- scales::pseudo_log_trans(sigma = 0.1, base = 10)
mid_water <- (tr_water$transform(0) - tr_water$transform(water_lim[1])) / diff(tr_water$transform(water_lim))
ore_lim
water_lim

p_ore <- ggplot() +
  # Land (fully covered by AWARE basins) light grey = no change; changed basins drawn on top
  geom_polygon(data = map1, aes(x = long, y = lat, group = group, fill = "No change"), colour = NA) +
  scale_fill_manual(values = c("No change" = "grey85"), name = NULL,
                    guide = guide_legend(order = 2, keywidth = unit(0.3, "cm"), keyheight = unit(0.3, "cm"))) +
  ggnewscale::new_scale_fill() +
  geom_sf(data = filter(map_basin, !is.na(ore_change)), aes(fill = ore_change), color = "grey30", linewidth = 0.05) +
  # Pseudo-log scale: basin changes span from about 10 Mt to above 10,000 Mt
  scale_fill_gradientn(
    colours = spectral,
    values = c(seq(0, mid_ore, length.out = 6), seq(mid_ore, 1, length.out = 6)[-1]),
    limits = ore_lim,
    transform = tr_ore,
    breaks = c(-1e4, -1000, -100, -10, 0, 10, 100, 1000),
    labels = c("–10,000", "", "–100", "", "0", "", "+100", ""),
    name = "Change in total ore extracted (Mt)",
    guide = guide_colorbar(direction = "horizontal", title.position = "top", title.hjust = 0.5,
                           barwidth = unit(5, "cm"), barheight = unit(0.25, "cm"), order = 1)
  ) +
  coord_sf(xlim = c(-155, 165), ylim = c(-52, 70)) +
  scale_x_continuous(breaks = NULL, name = "") +
  scale_y_continuous(breaks = NULL, name = "") +
  annotate("text", x = -150, y = -46, label = "a", fontface = "bold", colour = "#222222", size = 10.5 / ggplot2::.pt) +
  labs(title = "Change in total (2025–2050) ore extraction")

p_water <- ggplot() +
  geom_polygon(data = map1, aes(x = long, y = lat, group = group, fill = "No change"), colour = NA) +
  scale_fill_manual(values = c("No change" = "grey85"), name = NULL,
                    guide = guide_legend(order = 2, keywidth = unit(0.3, "cm"), keyheight = unit(0.3, "cm"))) +
  ggnewscale::new_scale_fill() +
  geom_sf(data = filter(map_basin, !is.na(water_change)), aes(fill = water_change), color = "grey30", linewidth = 0.05) +
  # Pseudo-log scale, same reason as panel a
  scale_fill_gradientn(
    colours = spectral,
    values = c(seq(0, mid_water, length.out = 6), seq(mid_water, 1, length.out = 6)[-1]),
    limits = water_lim,
    transform = tr_water,
    breaks = c(-100, -10, -1, 0, 1, 10, 100),
    labels = c("–100", "–10", "–1", "0", "+1", "+10", "+100"),
    name = "Change in total stress-weighted water use (billion m³ world-eq.)",
    guide = guide_colorbar(direction = "horizontal", title.position = "top", title.hjust = 0.5,
                           barwidth = unit(5, "cm"), barheight = unit(0.25, "cm"), order = 1)
  ) +
  coord_sf(xlim = c(-155, 165), ylim = c(-52, 70)) +
  scale_x_continuous(breaks = NULL, name = "") +
  scale_y_continuous(breaks = NULL, name = "") +
  annotate("text", x = -150, y = -46, label = "b", fontface = "bold", colour = "#222222", size = 10.5 / ggplot2::.pt) +
  labs(title = "Change in total (2025–2050) stress-weighted water use")

p_ore / p_water +
  plot_annotation(caption = "Net-zero demand scenario, least cost vs 10% cost increase scenario comparison.") &
  theme_pb("wide") &
  theme(
    plot.title = element_text(size = 9.5, face = "bold"),
    legend.text = element_text(size = 7),
    legend.title = element_text(size = 7),
    legend.position = "inside",
    legend.position.inside = c(0.6, 0.08),
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.box.just = "bottom",
    legend.spacing.x = unit(0.4, "cm"),
    legend.frame = element_rect(colour = "black", linewidth = 0.3),
    legend.ticks = element_line(colour = "black", linewidth = 0.3),
    legend.ticks.length = unit(0.08, "cm"),
    plot.caption = element_text(size = 7, colour = "grey40"),
    plot.margin = margin(1, 1, 1, 1)
  )

ggsave("Figures/ExtData-Figures/ExtFig7.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 18, height = 15)
ggsave("Figures/ExtData-Figures/ExtFig7.svg", ggplot2::last_plot(), units = "cm", width = 18, height = 15)
group_svg_layers("Figures/ExtData-Figures/ExtFig7.svg")

# EoF
