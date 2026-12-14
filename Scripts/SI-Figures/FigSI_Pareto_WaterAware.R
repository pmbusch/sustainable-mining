# SI Figures - NZE Pareto curves (cost vs stress-weighted water use) under
# uncertainty in water use per ton of ore and in AWARE characterization factors.
# Same design as Figure 2a ("Scripts/Figure2_ParetoCurves.R").
# Figures:
#   FigSI_Pareto_WaterIntensity: low / central / high water use per ton of ore
#   FigSI_Pareto_AwareDraws: P5-P95 band and median of 100 AWARE ensemble draws, plus baseline
# Reads (from "Scripts/SI-Figures/FigSI_Pareto_WaterAware_PrepareData.R"):
#   Results/Processed/Pareto_WaterIntensity.csv
#   Results/Processed/Pareto_AwareDraws.csv
#   Results/Processed/Pareto_AwareDraws_Band.csv
# Writes: Figures/SI/FigSI_Pareto_WaterIntensity.{png,svg}, Figures/SI/FigSI_Pareto_AwareDraws.{png,svg}
#         Figures/Data_Figures/FigSI_Pareto_WaterIntensity.csv, Figures/Data_Figures/FigSI_Pareto_AwareDraws.csv
# PBH Nov 2026

source("Scripts/00-Libraries.R", encoding = "UTF-8")

# Annotation text size: 8.5 pt (same as axis text in theme_pb_large), converted to mm
label_size <- 8.5 / ggplot2::.pt

df_water <- read.csv("Results/Processed/Pareto_WaterIntensity.csv")
df_aware <- read.csv("Results/Processed/Pareto_AwareDraws.csv")
df_band <- read.csv("Results/Processed/Pareto_AwareDraws_Band.csv")

df_aware_base <- df_aware |> filter(case == "Baseline")

# Shared axis limits (billion units), rounded to 0.5 trillion -------------------
xlim_all <- c(
  floor(min(df_water$Water_Impact, df_band$water_p05, df_aware_base$Water_Impact) / 500) * 500,
  ceiling(max(df_water$Water_Impact, df_band$water_p95, df_aware_base$Water_Impact) / 500) * 500
)
ylim_all <- c(
  floor(min(df_water$Cost, df_band$Cost, df_aware_base$Cost) / 500) * 500,
  ceiling(max(df_water$Cost, df_band$Cost, df_aware_base$Cost) / 500) * 500
)

# Water intensity figure -------------------
water_colors <- c("Low" = "#E8955A", "Central" = "#C44E00", "High" = "#7A3000")
water_labels <- c("Low" = "Low water use", "Central" = "Central", "High" = "High water use")

data_fig_w <- df_water |>
  mutate(case_name = water_labels[case]) |>
  dplyr::select(case, case_name, metric, Water_Impact, Cost, Water_cons, water_red_pct)
write.csv(data_fig_w, "Figures/Data_Figures/FigSI_Pareto_WaterIntensity.csv", row.names = FALSE)

df_opt_w <- data_fig_w |> filter(metric == "0%")
# Labels: Low below its least-cost point; Central below-left of its curve (at the 6% point); High above its curve (at the 6% point)
df_lab_w <- bind_rows(
  df_opt_w |>
    filter(case == "Low") |>
    mutate(lab_x = Water_Impact, lab_y = Cost - 0.03 * diff(ylim_all), lab_hjust = 0.5, lab_vjust = 1),
  data_fig_w |>
    filter(case == "Central", metric == "6%") |>
    mutate(lab_x = Water_Impact - 0.03 * diff(xlim_all), lab_y = Cost - 0.02 * diff(ylim_all), lab_hjust = 1, lab_vjust = 1),
  data_fig_w |>
    filter(case == "High", metric == "6%") |>
    mutate(lab_x = Water_Impact + 0.03 * diff(xlim_all), lab_y = Cost + 0.02 * diff(ylim_all), lab_hjust = 0, lab_vjust = 0)
)

df_opt_w_central <- df_opt_w |> filter(case == "Central")

ggplot(data_fig_w, aes(Water_Impact, Cost, col = case, group = case)) +
  # Guide lines (central case only) span from the axes to the least-cost point, as in Figure 2
  geom_segment(
    data = df_opt_w_central,
    aes(x = Water_Impact, xend = Water_Impact, y = ylim_all[1], yend = Cost),
    inherit.aes = FALSE,
    linetype = "dashed",
    col = "#999999",
    linewidth = 0.3
  ) +
  geom_segment(
    data = df_opt_w_central,
    aes(x = xlim_all[1], xend = Water_Impact, y = Cost, yend = Cost),
    inherit.aes = FALSE,
    linetype = "dashed",
    col = "#999999",
    linewidth = 0.3
  ) +
  geom_line(linewidth = 1.1) +
  annotate(
    "text",
    x = df_opt_w_central$Water_Impact - 0.02 * diff(xlim_all),
    y = df_opt_w_central$Cost - 0.03 * diff(ylim_all),
    label = "Least cost",
    col = "#666666",
    size = label_size,
    hjust = 1,
    vjust = 1
  ) +
  geom_text(data = df_opt_w_central, label = "★", col = "#BBBBBB", size = 4.5) +
  geom_text(
    data = df_lab_w,
    aes(x = lab_x, y = lab_y, label = case_name, hjust = lab_hjust, vjust = lab_vjust),
    size = label_size,
    fontface = "bold"
  ) +
  labs(
    x = "Total stress-weighted water use 2025-2050\n(trillion m³-eq)",
    y = "Total cost 2025-2050 ($T)"
  ) +
  scale_y_continuous(labels = ~ paste0("$", scales::comma(. / 1e3))) +
  scale_x_continuous(labels = ~ scales::comma(. / 1e3)) +
  scale_color_manual(values = water_colors) +
  guides(color = "none") +
  coord_cartesian(xlim = xlim_all, ylim = ylim_all, expand = FALSE) +
  theme_pb_large()

ggsave("Figures/SI/FigSI_Pareto_WaterIntensity.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 8.8, height = 8.8)
ggsave("Figures/SI/FigSI_Pareto_WaterIntensity.svg", ggplot2::last_plot(), units = "cm", width = 8.8, height = 8.8)
group_svg_layers("Figures/SI/FigSI_Pareto_WaterIntensity.svg")

# AWARE draws figure -------------------
n_draws <- n_distinct(df_aware$aware_draw, na.rm = TRUE)

data_fig_aw <- bind_rows(
  df_band |> mutate(series = "Draws band"),
  df_aware_base |> dplyr::select(metric, Water_Impact, Cost) |> mutate(series = "Baseline")
)
write.csv(data_fig_aw, "Figures/Data_Figures/FigSI_Pareto_AwareDraws.csv", row.names = FALSE)

df_opt_aw <- df_aware_base |> filter(metric == "0%")
# Band label: right of the band's P95 edge at the 3% point
lab_median <- df_band |> filter(metric == "3%")

ggplot() +
  geom_ribbon(data = df_band, aes(y = Cost, xmin = water_p05, xmax = water_p95), orientation = "y", fill = "#C44E00", alpha = 0.25) +
  geom_line(data = df_band, aes(water_median, Cost), orientation = "y", col = "#C44E00", linewidth = 1.1) +
  geom_line(data = df_aware_base, aes(Water_Impact, Cost), col = "#444444", linewidth = 0.6, linetype = "dashed") +
  geom_text(data = df_opt_aw, aes(Water_Impact, Cost), label = "★", col = "#444444", size = 4.5) +
  annotate(
    "text",
    x = lab_median$water_p95 + 0.03 * diff(xlim_all),
    y = lab_median$Cost,
    label = paste0("Median and P5-P95\nof ", n_draws, " AWARE draws"),
    col = "#C44E00",
    size = label_size,
    fontface = "bold",
    hjust = 0,
    vjust = 0,
    lineheight = 0.9
  ) +
  annotate(
    "text",
    x = df_opt_aw$Water_Impact,
    y = df_opt_aw$Cost - 0.03 * diff(ylim_all),
    label = "Baseline AWARE 2.0",
    col = "#444444",
    size = label_size,
    hjust = 0.5,
    vjust = 1
  ) +
  labs(
    x = "Total stress-weighted water use 2025-2050\n(trillion m³-eq)",
    y = "Total cost 2025-2050 ($T)"
  ) +
  scale_y_continuous(labels = ~ paste0("$", scales::comma(. / 1e3))) +
  scale_x_continuous(labels = ~ scales::comma(. / 1e3)) +
  coord_cartesian(xlim = xlim_all, ylim = ylim_all, expand = FALSE) +
  theme_pb_large()

ggsave("Figures/SI/FigSI_Pareto_AwareDraws.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 8.8, height = 8.8)
ggsave("Figures/SI/FigSI_Pareto_AwareDraws.svg", ggplot2::last_plot(), units = "cm", width = 8.8, height = 8.8)
group_svg_layers("Figures/SI/FigSI_Pareto_AwareDraws.svg")

# EoF
