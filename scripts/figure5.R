# ==============================================================================
# 加载依赖库
# ==============================================================================
library(tidyverse)
library(scales)
library(patchwork)
library(grid)

model_output <- if (refit) output_file("counterfactual_refit.rds") else input_file("counterfactual_reference.rds")
if (!file.exists(model_output)) stop("Missing model output: ", model_output)
model_data <- readRDS(model_output)
month_data_model <- model_data$month_data_model
all_validation_predictions <- model_data$all_validation_predictions
final_forecast_results_raw <- model_data$final_forecast_results_raw
# ==============================================================================
# 1. 明确定义：总体实体与 5 大传播途径（锁定 5 行）
# ==============================================================================
total_entity_name <- "Total_Class_B_NIDs"

transmission_5_groups <- c(
  "Respiratory", 
  "Fecal-Oral", 
  "Sexual and Blood-borne", 
  "Vector-borne", 
  "Zoonotic"
)

# 自定义排序：血液和呼吸排在最底两行
custom_trans_order <- c(
  "Sexual and Blood-borne",
  "Respiratory",
  "Vector-borne", 
  "Fecal-Oral",
  "Zoonotic"
)

# ==============================================================================
# 2. 统一全局学术排版主题 (SCI Academic Theme)
# ==============================================================================
base_font <- "Helvetica"

theme_sci <- function(base_size = 11) {
  theme_classic(base_size = base_size, base_family = base_font) %+replace%
    theme(
      text = element_text(family = base_font, color = "black"),
      axis.text = element_text(size = 9, color = "black"),
      axis.title = element_text(size = 10.5, face = "bold", color = "black"),
      axis.line = element_line(color = "black", linewidth = 0.6),
      axis.ticks = element_line(color = "black", linewidth = 0.6),
      axis.ticks.length = unit(0.15, "cm"),
      plot.title = element_text(size = 13, face = "bold", hjust = 0, margin = margin(b = 6, t = 4)),
      legend.text = element_text(size = 9.5, color = "black"),
      legend.title = element_text(size = 9.5, face = "bold", color = "black"),
      plot.margin = margin(t = 6, r = 8, b = 6, l = 8, unit = "pt")
    )
}

# ==============================================================================
# 3. Panel A: 全国总乙类传染病反事实序列图 (顶部通栏)
# ==============================================================================
plot_disease_counterfactual_dynamic <- function(
    target_disease = total_entity_name,
    full_data = month_data_model,
    validation_data = all_validation_predictions,
    forecast_data = final_forecast_results_raw
) {
  t_start <- as.Date("2015-01-01")
  t_event1 <- as.Date("2020-01-20")
  t_event2 <- as.Date("2020-03-11")
  t_event3 <- as.Date("2023-01-08")
  t_event4 <- as.Date("2023-05-05")
  t_end <- as.Date("2024-12-31")
  t_transition <- as.Date("2021-04-01")

  df_actual <- full_data %>%
    filter(disease_EN == target_disease, time >= t_start, time <= t_end) %>%
    arrange(time) %>%
    transmute(Date = as.Date(time), Observed = incidence)

  df_validation_raw <- validation_data %>%
    filter(Disease == target_disease, Date >= t_start, Date < t_event1) %>%
    arrange(Date)

  best_model <- df_validation_raw %>%
    distinct(Best_Model) %>%
    filter(!is.na(Best_Model)) %>%
    slice(1) %>%
    pull(Best_Model)

  df_validation <- df_validation_raw %>%
    transmute(Date = as.Date(Date), Validation_Predicted = .data[[best_model]])

  df_forecast <- forecast_data %>%
    filter(Disease == target_disease, Date >= as.Date("2020-01-01"), Date <= t_end) %>%
    arrange(Date) %>%
    transmute(
      Date = as.Date(Date),
      Counterfactual = Predicted_Baseline,
      Lower_95 = Lower_95,
      Upper_95 = Upper_95
    )

  df_connect <- bind_rows(
    df_validation %>% filter(Date == max(Date)) %>% transmute(Date, Prediction = Validation_Predicted),
    df_forecast %>% filter(Date == min(Date)) %>% transmute(Date, Prediction = Counterfactual)
  )

  y_max <- max(c(df_actual$Observed, df_validation$Validation_Predicted, df_forecast$Upper_95), na.rm = TRUE)
  y_min_data <- min(c(df_actual$Observed, df_validation$Validation_Predicted, df_forecast$Lower_95), na.rm = TRUE)
  y_range <- y_max - y_min_data
  y_min <- max(0, y_min_data - y_range * 0.05)

  banner_ymin <- y_max + y_range * 0.08
  banner_ymax <- y_max + y_range * 0.28
  text_y <- (banner_ymin + banner_ymax) / 2

  valid_breaks <- scales::extended_breaks()(c(y_min, banner_ymax))
  valid_breaks <- valid_breaks[valid_breaks < banner_ymin]
  y_vline_top <- max(valid_breaks, na.rm = TRUE)

  ggplot() +
    # 背景管控阶段
    annotate("rect", xmin = t_event1, xmax = t_transition, ymin = -Inf, ymax = banner_ymin,
             fill = "#f1c7b0", alpha = 0.55) +
    annotate("rect", xmin = t_transition, xmax = t_event3, ymin = -Inf, ymax = banner_ymin,
             fill = "#eee7ca", alpha = 0.55) +
    annotate("text", x = t_event1 + (t_transition - t_event1) / 2,
             y = banner_ymin - y_range * 0.05, label = "Acute phase",
             size = 3.6, color = "#444444", family = base_font) +
    annotate("text", x = t_transition + (t_event3 - t_transition) / 2,
             y = banner_ymin - y_range * 0.05, label = "Transition phase",
             size = 3.6, color = "#444444", family = base_font) +
    # 顶部横幅
    annotate("rect", xmin = t_start, xmax = t_event1, ymin = banner_ymin, ymax = banner_ymax,
             fill = "#4A6A8A", color = "#ffffff", linewidth = 0.4) +
    annotate("rect", xmin = t_event1, xmax = t_event3, ymin = banner_ymin, ymax = banner_ymax,
             fill = "#B55A52", color = "#ffffff", linewidth = 0.4) +
    annotate("rect", xmin = t_event3, xmax = t_end, ymin = banner_ymin, ymax = banner_ymax,
             fill = "#dc823d", color = "#ffffff", linewidth = 0.4) +
    annotate("text", x = t_start + (t_event1 - t_start) / 2, y = text_y,
             label = "Pre-COVID-19", color = "white", fontface = "bold", size = 4.2, family = base_font) +
    annotate("text", x = t_event1 + (t_event3 - t_event1) / 2, y = text_y,
             label = "COVID-19 control period", color = "white", fontface = "bold", size = 4.2, family = base_font) +
    annotate("text", x = t_event3 + (t_end - t_event3) / 2, y = text_y,
             label = "Post-control", color = "white", fontface = "bold", size = 4.2, family = base_font) +
    # 曲线
    geom_line(data = df_actual, aes(x = Date, y = Observed, color = "Observed", linetype = "Observed"),
              linewidth = 0.75) +
    geom_line(data = df_validation, aes(x = Date, y = Validation_Predicted,
                                        color = "Validation prediction", linetype = "Validation prediction"),
              linewidth = 0.75) +
    geom_line(data = df_connect, aes(x = Date, y = Prediction),
              color = "#35658C", linetype = "dashed", linewidth = 0.75) +
    geom_line(data = df_forecast, aes(x = Date, y = Counterfactual,
                                      color = "Counterfactual prediction", linetype = "Counterfactual prediction"),
              linewidth = 1.05) +
    # 关键节点虚线
    annotate("segment", x = t_event1, xend = t_event1, y = y_min, yend = y_vline_top,
             linetype = "dotted", linewidth = 0.6, color = "#555555") +
    annotate("segment", x = t_event2, xend = t_event2, y = y_min, yend = y_vline_top,
             linetype = "dotted", linewidth = 0.6, color = "#777777") +
    annotate("segment", x = t_event3, xend = t_event3, y = y_min, yend = y_vline_top,
             linetype = "dotted", linewidth = 0.6, color = "#555555") +
    annotate("segment", x = t_event4, xend = t_event4, y = y_min, yend = y_vline_top,
             linetype = "dotted", linewidth = 0.6, color = "#777777") +
    scale_color_manual(
      name = NULL,
      values = c(
        "Observed" = "#2C3E50",
        "Validation prediction" = "#6f8b51",
        "Counterfactual prediction" = "#35658C"
      )
    ) +
    scale_linetype_manual(
      name = NULL,
      values = c(
        "Observed" = "solid",
        "Validation prediction" = "longdash",
        "Counterfactual prediction" = "dashed"
      )
    ) +
    scale_x_date(limits = c(t_start, t_end), date_breaks = "1 year",
                 date_labels = "%Y", expand = c(0, 0)) +
    scale_y_continuous(
      expand = c(0, 0),
      limits = c(y_min, banner_ymax),
      breaks = function(limits) {
        b <- scales::extended_breaks()(limits)
        b[b < banner_ymin]
      },
      labels = scales::label_number(big.mark = ",")
    ) +
    # 核心：标题直接自带 A 标签
    labs(
      title = "",
      x = NULL, 
      y = "Monthly reported cases"
    ) +
    theme_sci() +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.text = element_text(size = 9.5, face = "bold"),
      legend.key.width = unit(1.4, "cm"),
      legend.margin = margin(t = -2, b = 2)
    )
}

p_A <- plot_disease_counterfactual_dynamic(target_disease = total_entity_name)


# ==============================================================================
# 4. Panel B: 全国总发病数年度相对偏离 (Bottom Left)
# ==============================================================================
df_annual_total <- final_forecast_results_raw %>%
  filter(Disease == total_entity_name) %>%
  mutate(Year = format(as.Date(Date), "%Y")) %>%
  group_by(Year) %>%
  summarise(
    Observed_Annual = sum(Observed, na.rm = TRUE),
    Counterfactual_Annual = sum(Predicted_Baseline, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Relative_Dev = (Observed_Annual - Counterfactual_Annual) / Counterfactual_Annual * 100
  )

p_B <- ggplot(df_annual_total, aes(x = Year, y = Relative_Dev)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.5) +
  geom_point(color = "#688944", shape = 16, size = 4.0) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0.18, 0.18))
  ) +
  # 核心：标题直接自带 B 标签
  labs(
    title = "",
    x = "Year",
    y = "Annual relative deviation (%)"
  ) +
  theme_sci() +
  theme(
    axis.title.x = element_text(size = 10.5, margin = margin(t = 6)),
    axis.title.y = element_text(size = 10.5, margin = margin(r = 6)),
    plot.margin = margin(t = 6, r = 14, b = 6, l = 8, unit = "pt")
  )


# ==============================================================================
# 5. Panel C: 5 大传播途径累计相对偏离哑铃图 (Bottom Middle)
# ==============================================================================
df_trans_period <- final_forecast_results_raw %>%
  filter(Disease %in% transmission_5_groups) %>%
  mutate(
    Date = as.Date(Date),
    Period = case_when(
       Date >= as.Date("2020-01-01") & Date < as.Date("2023-01-01") ~ "Class_A",
       Date >= as.Date("2023-02-01") & Date < as.Date("2025-01-01") ~ "Class_B",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Period)) %>%
  group_by(Period, Disease) %>%
  summarise(
    Observed_Total = sum(Observed, na.rm = TRUE),
    Counterfactual_Total = sum(Predicted_Baseline, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Relative_Dev = (Observed_Total - Counterfactual_Total) / Counterfactual_Total * 100
  )

df_dumbbell_rel <- df_trans_period %>%
  select(Disease, Period, Relative_Dev) %>%
  pivot_wider(id_cols = Disease, names_from = Period, values_from = Relative_Dev) %>%
  mutate(Disease = factor(Disease, levels = custom_trans_order)) %>%
  arrange(Disease)

df_dots_rel <- df_dumbbell_rel %>%
  pivot_longer(cols = c(Class_A, Class_B), names_to = "Period", values_to = "Relative_Dev") %>%
  mutate(
    Period_Label = ifelse(Period == "Class_A", 
                          "Class A management (Jan 2020–Dec 2022)",
                           "Class B management (Feb 2023–Dec 2024)")
  )

x_min_c <- min(df_dots_rel$Relative_Dev, na.rm = TRUE) * 1.15
x_max_c <- max(df_dots_rel$Relative_Dev, na.rm = TRUE) * 1.15

p_C <- ggplot() +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey65", linewidth = 0.5) +
  geom_segment(
    data = df_dumbbell_rel,
    aes(y = Disease, yend = Disease, x = x_min_c, xend = x_max_c),
    color = "#F0F0F0",
    linewidth = 0.8
  ) +
  geom_segment(
    data = df_dumbbell_rel,
    aes(y = Disease, yend = Disease, x = Class_A, xend = Class_B),
    color = "grey50",
    linewidth = 0.9
  ) +
  geom_point(
    data = df_dots_rel,
    aes(x = Relative_Dev, y = Disease, color = Period_Label),
    shape = 16,
    size = 3.8
  ) +
  scale_color_manual(
    name = NULL,
    values = c(
      "Class A management (Jan 2020–Dec 2022)" = "#82024E",
      "Class B management (Feb 2023–Dec 2024)" = "#1a5391"
    )
  ) +
  scale_x_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0.1, 0.1))
  ) +
  # 核心：标题直接自带 C 标签
  labs(
    title = "",
    x = "Cumulative relative deviation (%)",
    y = NULL
  ) +
  theme_sci() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    axis.text.y = element_text(size = 9.5, face = "bold"),
    plot.margin = margin(t = 6, r = 8, b = 6, l = 8, unit = "pt")
  )


# ==============================================================================
# 6. Panel D: 5 大传播途径累计绝对偏离哑铃图 (Bottom Right)
# ==============================================================================
df_abs_trans_period <- final_forecast_results_raw %>%
  filter(Disease %in% transmission_5_groups) %>%
  mutate(
    Date = as.Date(Date),
    Period_Key = case_when(
        Date >= as.Date("2020-01-01") & Date < as.Date("2023-01-01") ~ "Class_A",
        Date >= as.Date("2023-02-01") & Date < as.Date("2025-01-01") ~ "Class_B",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Period_Key)) %>%
  group_by(Period_Key, Disease) %>%
  summarise(
    Observed_Total = sum(Observed, na.rm = TRUE),
    Counterfactual_Total = sum(Predicted_Baseline, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Absolute_Dev = Observed_Total - Counterfactual_Total)

df_abs_dumbbell <- df_abs_trans_period %>%
  select(Disease, Period_Key, Absolute_Dev) %>%
  pivot_wider(id_cols = Disease, names_from = Period_Key, values_from = Absolute_Dev) %>%
  mutate(Disease = factor(Disease, levels = custom_trans_order)) %>%
  arrange(Disease)

df_abs_dots <- df_abs_dumbbell %>%
  pivot_longer(cols = c(Class_A, Class_B), names_to = "Period", values_to = "Absolute_Dev") %>%
  mutate(
    Period_Label = ifelse(Period == "Class_A", 
                          "Class A management (Jan 2020–Dec 2022)",
                          "Class B management (Feb 2023–Dec 2024)")
  )

track_xmin <- min(df_abs_dots$Absolute_Dev, na.rm = TRUE) * 1.08
track_xmax <- max(df_abs_dots$Absolute_Dev, na.rm = TRUE) * 1.08

p_D <- ggplot() +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey65", linewidth = 0.5) +
  geom_segment(
    data = df_abs_dumbbell,
    aes(y = Disease, yend = Disease, x = track_xmin, xend = track_xmax),
    color = "#F0F0F0",
    linewidth = 0.8
  ) +
  geom_segment(
    data = df_abs_dumbbell,
    aes(y = Disease, yend = Disease, x = Class_A, xend = Class_B),
    color = "grey50",
    linewidth = 0.9
  ) +
  geom_point(
    data = df_abs_dots,
    aes(x = Absolute_Dev, y = Disease, color = Period_Label),
    shape = 16,
    size = 3.8
  ) +
  scale_color_manual(
    name = NULL,
    values = c(
      "Class A management (Jan 2020–Dec 2022)" = "#82024E",
      "Class B management (Feb 2023–Dec 2024)" = "#1a5391"
    )
  ) +
  scale_x_continuous(
    labels = function(x) {
      parse(text = ifelse(
        x == 0,
        "0",
        gsub("e\\+?0*", " %*% 10^", scales::scientific_format(digits = 2)(x))
      ))
    },
    expand = expansion(mult = c(0.12, 0.12))
  ) +
  # 核心：标题直接自带 D 标签，彻底避免撞线！
  labs(
    title = "",
    x = "Cumulative absolute deviation (cases)",
    y = NULL
  ) +
  theme_sci() +
  theme(
    legend.position = "none",
    axis.text.y = element_blank(),
    plot.margin = margin(t = 6, r = 8, b = 6, l = 8, unit = "pt")
  )


# ==============================================================================
# 7. 组合拼接：告别 guides = "collect" 产生的重复与跑偏
# ==============================================================================
# 底部三图并列，给 B 图留足横向空间
bottom_row <- wrap_plots(
  p_B, p_C, p_D,
  nrow = 1,
  widths = c(1.45, 1.45, 1.45)
)

final_combined_figure <- wrap_plots(
  p_A, 
  bottom_row,
  ncol = 1,
  heights = c(1.25, 1.0)
) +
plot_annotation(
  tag_levels = "A" # 自动按顺序标记 A, B, C, D
) &
theme(
  plot.tag = element_text(
    size = 14,          # 标签字号大小（可根据需要微调为 13-16）
    face = "bold",      # 标签加粗
    family = base_font  # 统一使用无衬线字体
  ),
  plot.tag.position = "topleft" # 确保标签停靠在左上角留白处，避免压盖坐标轴
)


# ==============================================================================
# 8. 保存为符合 SCI 出版的矢量 PDF
# ==============================================================================
ggsave(
  filename = output_file(if (refit) "figure5_counterfactual_refit.pdf" else "figure5_counterfactual_reference.pdf"),
  plot = final_combined_figure,
  device = "pdf",
  useDingbats = FALSE,
  width = 18,
  height = 11.0,
  units = "in",
  bg = "white"
)
