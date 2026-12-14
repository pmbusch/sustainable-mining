# ============================================================
# Figure 2 - Desalination Cost Curves (Panels E and F)
# Panel E: Pareto curves by desalination cost scenario (NZE)
# Panel F: Mineral-level decomposition at $0.5/m3 desalination cost
# PBH Apr 2026
# ============================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/00a-Common Variables.R", encoding = "UTF-8")

# ============================================================
# 00. COMMON INPUTS ------------------------------------------
# ============================================================

label_text <- 7

demand <- read.csv("Parameters/IEA_Demand.csv")
(dict_scen <- tibble(Scenario = Scenario, name = scen_name))

# fmt: skip
metric_levels <- c("No Water Constraint","0%","0.5%","1%","2%","3%","4%","5%","6%","8%","10%","12%","15%","20%","25%")

mineral_decomp_CostDes <- read.csv("Results/Processed/mineral_decomp_CostDes.csv")

# ============================================================
# DEMAND DATA (needed for NZE baseline in Panel E) -----------
# ============================================================

runs <- list.files("Results/Optimization/DemandScenario", pattern = "Metrics.*", recursive = TRUE, full.names = TRUE)
obj <- do.call(
  rbind,
  lapply(runs, function(folder_path) {
    transform(
      read.csv(folder_path),
      folder_path = folder_path,
      file_name = basename(folder_path),
      Scenario = basename(dirname(folder_path))
    )
  })
)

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

df_demand <- obj |>
  filter(!is.na(Scenario)) |>
  dplyr::select(-Units) |>
  pivot_wider(names_from = Parameter, values_from = Value) |>
  mutate(
    Water_cons = Water / 1e3,
    Cost = Cost / 1e3,
    Water_Impact = `Water impact` / 1e3
  ) |>
  mutate(`Water impact` = NULL) |>
  filter(!str_detect(metric, "Water")) |>
  arrange(Scenario, metric)

df_opt_a <- df_demand |> filter(metric == "0%", Scenario == "NZE")

# ============================================================
# PANEL E - DESALINATION COST CURVE (NZE) -------------------
# ============================================================

runs <- list.files(
  "Results/Optimization/DesCostScenario/NZE/FI100",
  pattern = "Metrics.*",
  recursive = TRUE,
  full.names = TRUE
)
obj <- do.call(
  rbind,
  lapply(runs, function(folder_path) {
    transform(
      read.csv(folder_path),
      folder_path = folder_path,
      file_name = basename(folder_path),
      Scenario = basename(dirname(folder_path))
    )
  })
)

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
  ) |>
  mutate(
    Scenario = case_when(
      Scenario == "DC025" ~ "$0.25/m3",
      Scenario == "DC05" ~ "$0.5/m3",
      Scenario == "DC1" ~ "$1.0/m3",
      Scenario == "DC15" ~ "$1.5/m3",
      Scenario == "DC2" ~ "$2.0/m3",
      Scenario == "DC25" ~ "$2.5/m3",
      Scenario == "DC5" ~ "$5.0/m3",
      Scenario == "DC10" ~ "$10/m3",
      TRUE ~ Scenario
    ) |>
      factor(levels = c("$0.25/m3", "$0.5/m3", "$1.0/m3", "$1.5/m3", "$2.0/m3", "$2.5/m3", "$5.0/m3", "$10/m3"))
  )

table(obj$Scenario)
table(obj$metric)
table(obj$Parameter)

df_des <- obj |>
  filter(!is.na(Scenario)) |>
  dplyr::select(-Units) |>
  filter(!str_detect(metric, "Water")) |>
  pivot_wider(names_from = Parameter, values_from = Value) |>
  mutate(
    Water_cons = Water / 1e3, # billion m3
    Cost = Cost / 1e3, # billion USD (discounted)
    Water_Impact = `Water impact` / 1e3 # billion m3 world-eq
  ) |>
  mutate(`Water impact` = NULL) |>
  arrange(Scenario, metric)

df_des <- df_des |> dplyr::select(Scenario, metric, Cost, Water_Impact)
df_des <- df_des |> mutate(desCost = as.numeric(str_remove_all(Scenario, "\\$|\\/|m3")))
table(df_des$desCost)

# add NZE no desalination demand
df_demand_aux <- df_demand |>
  filter(Scenario == "NZE") |>
  dplyr::select(Cost, Water_Impact, metric) |>
  mutate(Scenario = "No Desalination", desCost = 25)
df_des <- rbind(df_des, df_demand_aux)

# Contour polygons
ext_pts_e <- df_des |>
  group_by(desCost) |>
  arrange(Water_Impact) |>
  summarise(
    x_left = first(Water_Impact),
    y_left = first(Cost),
    s_left = (Cost[2] - Cost[1]) / (Water_Impact[2] - Water_Impact[1]),
    x_right = last(Water_Impact),
    y_right = last(Cost),
    s_right = (Cost[n()] - Cost[n() - 1]) / (Water_Impact[n()] - Water_Impact[n() - 1]),
    .groups = "drop"
  )

extra_l_e <- ext_pts_e |>
  rowwise() |>
  mutate(Water_Impact = list(seq(min(df_des$Water_Impact) * 0.9, x_left, length.out = 30)[-30])) |>
  tidyr::unnest(Water_Impact) |>
  mutate(Cost = y_left + s_left * (Water_Impact - x_left)) |>
  ungroup() |>
  select(desCost, Water_Impact, Cost)

extra_r_e <- ext_pts_e |>
  rowwise() |>
  mutate(Water_Impact = list(seq(x_right, max(df_des$Water_Impact) * 1.1, length.out = 30)[-1])) |>
  tidyr::unnest(Water_Impact) |>
  mutate(Cost = y_right + s_right * (Water_Impact - x_right)) |>
  ungroup() |>
  select(desCost, Water_Impact, Cost)

data_fig_ext_e <- bind_rows(df_des |> select(desCost, Water_Impact, Cost), extra_l_e, extra_r_e) |>
  arrange(desCost, Water_Impact)

# add fake curves to anchor polygon fill
data_fig_ext_e <- rbind(
  data_fig_ext_e,
  filter(data_fig_ext_e, desCost == 0.25) |> mutate(desCost = 0, Cost = Cost - 2000),
  filter(data_fig_ext_e, desCost == 25) |> mutate(desCost = 30, Cost = Cost + 10000)
)

scens_e <- sort(unique(data_fig_ext_e$desCost), decreasing = TRUE)

bands_e <- purrr::map_dfr(seq_len(length(scens_e) - 1), function(i) {
  s1 <- scens_e[i]
  s2 <- scens_e[i + 1]
  d1 <- filter(data_fig_ext_e, desCost == s1)
  d2 <- filter(data_fig_ext_e, desCost == s2)
  tibble(
    Water_Impact = c(d1$Water_Impact, rev(d2$Water_Impact)),
    Cost = c(d1$Cost, rev(d2$Cost)),
    band = paste0(s1, "-", s2),
    band_legend = s1
  )
})

data_fig_e <- df_des
df_opt_e <- df_des |> filter(metric == "0%", Scenario == "No Desalination")

p_e <- ggplot(data_fig_e, aes(Water_Impact, Cost, col = Scenario)) +
  geom_vline(xintercept = df_opt_a$Water_Impact, linetype = "dashed", col = "#999999", linewidth = 0.3) +
  geom_hline(yintercept = df_opt_a$Cost, linetype = "dashed", col = "#999999", linewidth = 0.3) +
  geom_line(linewidth = 0.8) +
  geom_text(
    data = filter(data_fig_e, metric == "0%", !(Scenario %in% c("$2.0/m3", "$0.25/m3", "$1.5/m3"))),
    aes(label = Scenario),
    nudge_y = 60 * c(-0.85, -0.3, 0, 0.3, 0.8, -1),
    nudge_x = 500 * c(0, 0.7, 0.8, 0.7, 0.5, -1.6),
    size = label_text * 5 / 14 * 0.8,
    hjust = 0.5,
    lineheight = 0.7
  ) +
  # fmt: skip
  annotate("text",x = df_opt_e$Water_Impact + 100,y = df_opt_e$Cost + 100,
    label = "Optimal Cost",col = "#999999",size = label_text * 5 / 14 * 0.8,hjust = 0.1,angle = 90) +
  geom_point(data = df_opt_e, col = "#999999", size = 0.6) +
  labs(
    x = expression("Freshwater Impact 2025-2050 (billion " ~ m^3 * "-eq)"),
    y = "Cost 2025-2050 (billion USD)",
    col = ""
  ) +
  scale_color_manual(values = rev(RColorBrewer::brewer.pal(9, "Spectral"))) +
  scale_y_continuous(
    labels = dollar_format(big.mark = ",", prefix = "$"),
    sec.axis = sec_axis(
      ~ (. - df_opt_e$Cost) / df_opt_e$Cost,
      name = "Change in Cost relative to Optimal Cost NZE (%)",
      labels = scales::percent
    )
  ) +
  scale_x_continuous(
    labels = scales::label_comma(),
    sec.axis = sec_axis(
      ~ (. - df_opt_e$Water_Impact) / df_opt_e$Water_Impact,
      name = "Change in Freshwater Impact relative to Optimal Cost NZE (%)",
      labels = scales::percent
    )
  ) +
  guides(color = "none", fill = "none") +
  coord_cartesian(
    xlim = c(min(data_fig_e$Water_Impact) * 0.95, max(data_fig_e$Water_Impact) * 1.05),
    ylim = c(min(data_fig_e$Cost) * 0.95, max(data_fig_e$Cost) * 1.05),
    expand = FALSE
  ) +
  theme_pb_large() +
  theme(
    legend.position = "none",
    axis.title.y.right = element_text(size = 7),
    axis.text.y.right = element_text(size = 7),
    axis.title.x.top = element_text(size = 7),
    axis.text.x.top = element_text(size = 7)
  )
p_e

# fmt: skip
ggsave("Figures/Test_FigurePanels/Fig2_Demand_Des.png", ggplot2::last_plot(), units = 'cm', dpi = 600, width = 8.7, height = 8.7)

# ============================================================
# PANEL F - MINERAL DECOMPOSITION (Des Cost at 0.5/m3) ------
# ============================================================

data_fig_f <- mineral_decomp_CostDes |>
  mutate(metric = factor(metric, levels = metric_levels)) |>
  filter(Scenario == "$0.5/m3", metric != "No Water Constraint") |>
  dplyr::select(Scenario, metric, contains("perTon")) |>
  pivot_longer(cols = -c(Scenario, metric), names_to = c("Mineral", "Type"), names_sep = "_", values_to = "Value") |>
  pivot_wider(names_from = Type, values_from = Value) |>
  mutate(
    lab_metric = case_when(
      metric == "0%" ~ "Optimal Cost",
      metric == "0.5%" ~ paste0(metric, " Cost Increase"),
      TRUE ~ as.character(metric)
    )
  )

names(data_fig_f) <- names(data_fig_f) |> str_remove("perTon")

p_f <- ggplot(data_fig_f, aes(Water, Cost, col = Mineral)) +
  geom_line() +
  geom_text(
    data = filter(data_fig_f, metric == "0%", !(Mineral %in% c("Cobalt", "Nickel"))),
    aes(label = Mineral),
    nudge_y = 1000 * c(-1, -1),
    nudge_x = c(0, -1000),
    size = label_text * 5 / 14 * 0.8,
    hjust = 0.5
  ) +
  labs(x = expression("Freshwater Impact (" ~ m^3 * "-eq per ton)"), y = "Cost (USD per ton)", col = "") +
  scale_y_continuous(labels = dollar_format(big.mark = ",", prefix = "$")) +
  scale_x_continuous(labels = scales::label_comma()) +
  scale_color_manual(values = minerals_colors) +
  theme_pb_large() +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    axis.title.y.right = element_text(size = 5),
    axis.text.y.right = element_text(size = 5),
    axis.title.x.top = element_text(size = 5),
    axis.text.x.top = element_text(size = 5),
    strip.placement = "outside"
  )
p_f

# Zoom version cobalt and nickel
data_fig_f |> group_by(Mineral) |> reframe(max_w = max(Water), min_w = min(Water), max_c = max(Cost), min_c = min(Cost))
pf_nickel <- p_f %+%
  (data = filter(data_fig_f, Mineral == 'Nickel')) +
  geom_text(
    data = filter(data_fig_f, metric == "0%", Mineral == "Nickel"),
    aes(label = Mineral),
    nudge_y = 150,
    nudge_x = -100,
    size = label_text * 5 / 14 * 0.8,
    hjust = 0.5
  ) +
  coord_cartesian(xlim = c(340, 770), ylim = c(6910, 7190), expand = FALSE, clip = "on") +
  labs(x = "", y = "") +
  scale_x_continuous(breaks = c(400, 500, 600, 700), labels = scales::label_comma()) +
  scale_y_continuous(breaks = c(7000, 7100), labels = dollar_format(big.mark = ",", prefix = "$")) +
  theme(
    axis.title = element_text(color = "#999999"),
    panel.border = element_rect(color = "#999999", fill = NA),
    axis.text = element_text(size = 4, color = "#999999"),
    plot.margin = margin(0, 0, 0, 0),
    panel.spacing = unit(0, "pt")
  )

pf_cobalt <- p_f %+%
  (data = filter(data_fig_f, Mineral == 'Cobalt')) +
  geom_text(
    data = filter(data_fig_f, metric == "0%", Mineral == "Cobalt"),
    aes(label = Mineral),
    nudge_y = 400,
    nudge_x = -40,
    size = label_text * 5 / 14 * 0.8,
    hjust = 0.5
  ) +
  coord_cartesian(xlim = c(650, 810), ylim = c(10400, 11300), expand = FALSE, clip = "on") +
  labs(x = "", y = "") +
  scale_x_continuous(breaks = c(700, 800), labels = scales::label_comma()) +
  scale_y_continuous(breaks = c(10500, 11000), labels = dollar_format(big.mark = ",", prefix = "$")) +
  theme(
    axis.title = element_text(color = "#999999"),
    panel.border = element_rect(color = "#999999", fill = NA),
    axis.text = element_text(size = 4, color = "#999999"),
    plot.margin = margin(0, 0, 0, 0),
    panel.spacing = unit(0, "pt")
  )

library(patchwork)
p_f_fig <- p_f +
  annotate(
    "text",
    x = Inf, y = Inf,
    label = "f",
    hjust = 1.2, vjust = 1.2,
    fontface = "bold",
    size = 14 * 5 / 14 * 0.8,
    colour = "black"
  ) +
  labs(title = bquote(bold("Desalination Cost $0.5 " ~ "per m"^3))) +
  theme(plot.title = element_text(hjust = 0.5)) +
  # fmt: skip
  annotate("segment",xend = 2000,y = 7000,x = 13500,yend = 7000,arrow = arrow(length = unit(0.15, "cm")),linewidth = 0.2,colour = "#999999") +
  # fmt: skip
  annotate("segment",xend = 2000,y = 11000,x = 13500,yend = 11000,arrow = arrow(length = unit(0.15, "cm")),linewidth = 0.2,colour = "#999999") +
  inset_element(pf_nickel, left = 0.25, bottom = 0.07, right = 0.68, top = 0.37) +
  inset_element(pf_cobalt, left = 0.25, bottom = 0.37, right = 0.68, top = 0.67)
p_f_fig
# fmt: skip
ggsave("Figures/Test_FigurePanels/Fig2F.png", ggplot2::last_plot(), units = 'cm', dpi = 600, width = 8.7, height = 8.7)

# ============================================================
# ASSEMBLE FIGURE (E + F) -----------------------------------
# ============================================================
library(patchwork)
# fmt: skip
p_e_fig <- p_e + annotate("text",x = Inf, y = Inf,label = "e",hjust = 1.2, vjust = 1.2,fontface = "bold",size = 14 * 5 / 14 * 0.8,colour = "black")+
  labs(title="Cost Desalination Levels")+theme(plot.title = element_text(hjust = 0.5))

fig2_desal <- (p_e_fig | p_f_fig) + plot_layout(guides = "collect") &
  theme(
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA)
  )
fig2_desal
ggsave("Figures/Fig2_DesalCurves.png", fig2_desal, units = "cm", dpi = 600, width = 8.8 * 2, height = 8.7)
ggsave("Figures/Fig2_DesalCurves.svg", fig2_desal, units = "cm", dpi = 600, width = 8.8 * 2, height = 8.7)
group_svg_layers("Figures/Fig2_DesalCurves.svg")

# EoF
