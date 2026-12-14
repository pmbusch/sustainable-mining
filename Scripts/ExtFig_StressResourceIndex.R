# Ext. Data Figure: bivariate map of basin water stress x mineral ore resources
# Each AWARE basin is classified by water stress (fixed classes: <20%, 20-40%, >40%)
# and by total ore resources of all deposits in the basin (terciles among basins with deposits).
# Reads: Inputs/AWARE/AWARE20_Native_CFs_geospatial.kmz, Parameters/AWARE_Basin_Stress.csv, Parameters/Deposit.csv
# Writes: Figures/ExtData-Figures/ExtFig1.png/.svg,
#         Figures/Data_Figures/ExtFig_StressResourceIndex.csv
# PBH Nov 2026

source("Scripts/00-Libraries.R", encoding = "UTF-8")
library(patchwork)
source("Scripts/00a-Common Variables.R", encoding = "UTF-8")

# LOAD -----------

## Basemap of water stress ----------
unzip("Inputs/AWARE/AWARE20_Native_CFs_geospatial.kmz", exdir = "kmz_unzip")
k <- st_read("kmz_unzip/doc.kml")
cf_map <- st_make_valid(k) |> st_zm() |> st_cast("MULTIPOLYGON")
cf_map$Basin_ID <- as.numeric(str_remove(cf_map$Name, "CFs for Basin_ID "))
aware_basin <- read.csv("Parameters/AWARE_Basin_Stress.csv")
cf_map <- left_join(cf_map, aware_basin, by = "Basin_ID")

## Deposits ----------
deposits <- read.csv("Parameters/Deposit.csv")

# Brine check: ore tonnage of brines vs hard rock (decide before using resources_ore as is)
deposits |>
  group_by(PRIMARY_COMMODITY, mine_type) |>
  summarise(
    n = n(),
    ore_Mt_median = median(resources_ore) / 1e6,
    ore_Mt_max = max(resources_ore) / 1e6,
    ore_Mt_total = sum(resources_ore) / 1e6,
    water_m3_t_median = median(water),
    water_m3_t_min = min(water),
    water_m3_t_max = max(water),
    water_Mm3_total = sum(resources_ore * water) / 1e6, # water embedded in resources
    .groups = "drop"
  ) |>
  print(n = 50)

sum(is.na(deposits$Basin_ID)) # deposits without basin

# INDEX ------------

# Total ore resources per basin (all minerals)
basin_ore <- deposits |>
  filter(!is.na(Basin_ID)) |>
  group_by(Basin_ID) |>
  summarise(resources_ore = sum(resources_ore) / 1e6, n_deposits = n(), .groups = "drop") |> # Mt ore
  filter(resources_ore > 0) |>
  left_join(dplyr::select(aware_basin, Basin_ID, stress), by = "Basin_ID")
sum(is.na(basin_ore$stress)) # mining basins without stress value

# Resource classes: terciles among basins with deposits, rounded to 100 and 700 Mt
quantile(basin_ore$resources_ore, c(1 / 3, 2 / 3)) # 99 and 711 Mt
ore_cuts <- c(100, 700)

basin_ore <- basin_ore |>
  mutate(
    stress_class = cut(stress, c(-Inf, 0.2, 0.4, Inf), labels = c("1", "2", "3"), right = FALSE),
    ore_class = cut(resources_ore, c(-Inf, ore_cuts, Inf), labels = c("1", "2", "3")),
    bi_class = paste0(stress_class, "-", ore_class)
  )
table(basin_ore$stress_class, basin_ore$ore_class)

# High stress x high ore summary
basin_ore |>
  group_by(bi_class) |>
  summarise(n_basins = n(), ore_Mt = sum(resources_ore), .groups = "drop") |>
  mutate(share_ore = ore_Mt / sum(ore_Mt)) |>
  print()

# Bivariate palette (stress = red axis, ore = blue axis), "stress-ore"
bi_colors <- c(
  "1-1" = "#e8e8e8", "2-1" = "#e4acac", "3-1" = "#c85a5a",
  "1-2" = "#b0d5df", "2-2" = "#ad9ea5", "3-2" = "#985356",
  "1-3" = "#64acbe", "2-3" = "#627f8c", "3-3" = "#574249"
)

# SAVE FIGURE DATA ------------
write.csv(basin_ore, "Figures/Data_Figures/ExtFig_StressResourceIndex.csv", row.names = FALSE)

# FIGURE ------------

map_bi <- cf_map |>
  dplyr::select(Basin_ID) |>
  inner_join(dplyr::select(basin_ore, Basin_ID, bi_class), by = "Basin_ID") |>
  filter(!is.na(bi_class) & !str_detect(bi_class, "NA"))

map1 <- map_data('world')
p_map <- ggplot() +
  theme_minimal(8) +
  geom_polygon(data = map1, mapping = aes(x = long, y = lat, group = group), col = NA, fill = "white") +
  # all basin borders, no fill
  geom_sf(data = cf_map, fill = NA, color = "grey70", linewidth = 0.05) +
  # basins with deposits, bivariate class
  geom_sf(data = map_bi, aes(fill = bi_class), color = "grey30", linewidth = 0.05) +
  scale_fill_manual(values = bi_colors, guide = "none") +
  coord_sf(xlim = c(-155, 165), ylim = c(-52, 70)) +
  scale_y_continuous(breaks = NULL, name = "") +
  scale_x_continuous(breaks = NULL, name = "") +
  theme(
    panel.grid = element_blank(),
    plot.margin = margin(1, 1, 1, 1),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6)
  )

# Bivariate legend (3x3 tiles)
ore_labels <- c("<100", "100–700", ">700")
p_leg <- expand_grid(stress_class = 1:3, ore_class = 1:3) |>
  mutate(bi_class = paste0(stress_class, "-", ore_class)) |>
  ggplot(aes(x = stress_class, y = ore_class, fill = bi_class)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_manual(values = bi_colors, guide = "none") +
  scale_x_continuous(breaks = 1:3, labels = c("<20%", "20–40%", ">40%"), expand = c(0, 0)) +
  scale_y_continuous(breaks = 1:3, labels = ore_labels, expand = c(0, 0)) +
  labs(x = "Water stress", y = "Ore resources (Mt)") +
  coord_fixed(ratio = 0.6) + # tiles wider than tall so x labels fit
  theme_minimal(7) +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = 7),
    axis.title = element_text(size = 7),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(2, 2, 2, 2)
  )

p_map <- p_map + theme(plot.background = element_rect(fill = "transparent", color = NA))
p_map +
  inset_element(p_leg, left = 0.01, bottom = 0.02, right = 0.25, top = 0.39)

ggsave("Figures/ExtData-Figures/ExtFig1.png", ggplot2::last_plot(), units = 'cm', dpi = 600, width = 18, height = 7.5)
ggsave("Figures/ExtData-Figures/ExtFig1.svg", ggplot2::last_plot(), units = 'cm', width = 18, height = 7.5)
group_svg_layers("Figures/ExtData-Figures/ExtFig1.svg")

# EoF
