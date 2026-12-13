library(tidyverse)
library(sf)
library(spdep)
library(ggspatial)
library(classInt)
library(patchwork)
library(grid)

# ==============================================================================
# 1. 读取基础地图与发病率数据
# ==============================================================================
prov <- st_read(input_file("maps", "china_provinces.shp"), quiet = TRUE)
china_full <- st_read(input_file("maps", "china_full.geojson"), quiet = TRUE)
incidence_data <- read_csv(input_file("regional_rates_2005_2019_2024.csv"), show_col_types = FALSE)

pooled_rates <- incidence_data %>%
  filter(
    time %in% c(2005, 2019, 2024),
    disease_EN == "Total"
  ) %>%
  pull(incidence_rate) %>%
  na.omit()

raw_jenks <- classIntervals(pooled_rates, n = 6, style = "jenks")$brks
print("Jenks 理论断点原始值:")
print(round(raw_jenks, 1))

sf_use_s2(FALSE)
crop_box <- c(xmin = 73, ymin = 18, xmax = 136, ymax = 54)
china_mainland <- china_full %>% st_make_valid() %>% st_crop(crop_box)


# ==============================================================================
# 2. 全局配色标准与全分类常量
# ==============================================================================
rate_colors <- c(
  "≤155"    = "#D8E5F4", 
  "156-205" = "#BACADF", 
  "206-265" = "#6b81a2", 
  "266-330" = "#536c93", 
  "331-400" = "#224274", 
  ">400"    = "#061f46",
  "no data" = "#ede9e9"
)

all_lisa_levels <- c("high-high", "high-low", "low-high", "low-low", "non-significant", "no data")

lisa_palette <- c(
  "high-high"       = "#B55A52",  # 深红
  "high-low"        = "#E1A7A1",  # 浅红
  "low-high"        = "#9EB3C7",  # 浅蓝
  "low-low"         = "#4A6A8A",  # 深蓝
  "non-significant" = "white",    # 白色
  "no data"         = "#EDE9E9"   # 浅灰
)


# ==============================================================================
# 3. 南海九段线小图构建函数
# ==============================================================================
build_scs <- function(data_sf, fill_var, fill_vals) {
  ggplot() +
    geom_sf(data = data_sf, aes(fill = .data[[fill_var]]), color = NA, show.legend = FALSE) +
    scale_fill_manual(values = fill_vals, na.value = "#fbfbfb") +
    geom_sf(data = china_full, fill = NA, color = "black", linewidth = 0.35) +
    coord_sf(
      xlim = c(117131.4, 2115095),
      ylim = c(-4028017, -1877844),
      crs = "+proj=laea +lat_0=40 +lon_0=104"
    ) +
    theme_void() +
    theme(
      aspect.ratio = 1.25,
      panel.border = element_rect(colour = "#424242", fill = NA, linewidth = 0.6),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.margin = unit(c(0, 0, 0, 0), "mm")
    )
}


# ==============================================================================
# 4. 发病率空间分布图 (A, B, C)
# ==============================================================================
build_incidence_plot <- function(target_year, tag_letter) {
  dat <- incidence_data %>% 
    filter(time == target_year, disease_EN == "Total")
  
  map_df <- prov %>% 
    left_join(dat, join_by(name == region)) %>%
    mutate(
      Rate_Group = cut(
        incidence_rate, 
        breaks = c(0, 155, 205, 265, 330, 400, Inf),
        labels = c("≤155", "156-205", "206-265", "266-330", "331-400", ">400"),
        include.lowest = TRUE
      ),
      Rate_Group = fct_na_value_to_level(Rate_Group, level = "no data")
    )
  
  map_mainland <- map_df %>% st_make_valid() %>% st_crop(crop_box)
  
  # 期刊标准排版：精炼主标题，解决左右重叠撞车
  sub_title_text <- paste0(tag_letter, "   Reported Class A and B incidence, ", target_year)
  
  p_main <- ggplot() +
    geom_sf(data = china_mainland, color = "grey75", linewidth = 0.35) +
    geom_sf(data = map_mainland, aes(fill = Rate_Group), color = NA) +
    scale_fill_manual(
      values = rate_colors,
      name = NULL,
      guide = guide_legend(
        keywidth = unit(0.35, "cm"),
        keyheight = unit(0.26, "cm"),
        byrow = TRUE
      )
    ) +
    geom_sf(data = map_mainland, fill = NA, color = "#4e4e4e", linewidth = 0.35) +
    coord_sf(ylim = c(19.21169, 53.56327)) +
    theme_void() +
    labs(title = sub_title_text) +
    theme(
      plot.title = element_text(size = 10, face = "bold", hjust = 0, margin = margin(t = 2, b = 4)),
      legend.position = c(0.03, 0.01),
      legend.justification = c("left", "bottom"),
      legend.background = element_rect(fill = alpha("white", 0.6), colour = NA),
      legend.text = element_text(color = "black", size = 8.5),
      legend.key.spacing.y = unit(0.01, "cm"),
      plot.margin = margin(t = 2, r = 4, b = 2, l = 4, unit = "mm")
    )
  
  scs <- build_scs(map_df, "Rate_Group", rate_colors)
  
  p_final <- p_main +
    annotation_scale(
      location = "bl",
      text_cex = 0.8,
      width_hint = 0.12,
      tick_height = 0.5,
      style = "ticks",
      unit_category = "metric",
      pad_x = unit(4.0, "cm"),
      pad_y = unit(0.18, "cm")
    ) +
    annotation_north_arrow(
      location = "tl",
      which_north = "true",
      style = north_arrow_fancy_orienteering(text_size = 7.5),
      height = unit(1.0, "cm"),
      width = unit(1.0, "cm"),
      pad_x = unit(0.1, "cm"),
      pad_y = unit(0.2, "cm")
    ) +
    inset_element(scs, left = 0.82, bottom = 0.0, right = 0.99, top = 0.32)
  
  return(p_final)
}


# ==============================================================================
# 5. 空间自相关与 LISA 聚类图 (D, E, F)
# ==============================================================================
build_lisa_plot <- function(target_year, tag_letter) {
  dat <- incidence_data %>% 
    filter(time == target_year, disease_EN == "Total")
  
  map_df <- prov %>% left_join(dat, join_by(name == region))
  
  # 莫兰计算
  map_data_valid <- map_df %>% filter(!is.na(incidence_rate))
  neighbors <- poly2nb(map_data_valid, queen = TRUE)
  weights <- nb2listw(neighbors, style = "W", zero.policy = TRUE)
  
  global_moran <- moran.test(map_data_valid$incidence_rate, weights, zero.policy = TRUE)
  moran_I <- global_moran$estimate[1]
  moran_Z <- global_moran$statistic
  moran_P <- global_moran$p.value
  
  p_str <- if(moran_P < 0.001) "P < 0.001" else sprintf("P = %.3f", moran_P)
  moran_label <- sprintf("Global Moran's I = %.3f, Z = %.3f, %s", moran_I, moran_Z, p_str)
  
  # LISA 分组
  local_moran <- localmoran(map_data_valid$incidence_rate, weights, zero.policy = TRUE)
  map_data_valid$scaled_rate <- as.numeric(scale(map_data_valid$incidence_rate))
  map_data_valid$lagged_rate <- as.numeric(lag.listw(weights, map_data_valid$scaled_rate, zero.policy = TRUE))
  map_data_valid$p_value <- local_moran[, 5]
  
  map_data_valid <- map_data_valid %>%
    mutate(LISA_class = case_when(
      p_value >= 0.05 ~ "non-significant",
      scaled_rate > 0 & lagged_rate > 0 ~ "high-high",
      scaled_rate < 0 & lagged_rate < 0 ~ "low-low",
      scaled_rate < 0 & lagged_rate > 0 ~ "low-high",
      scaled_rate > 0 & lagged_rate < 0 ~ "high-low",
      TRUE ~ "non-significant"
    ))
  
  map_lisa <- china_full %>%
    left_join(map_data_valid %>% st_drop_geometry() %>% select(name, LISA_class), by = "name") %>%
    mutate(LISA_class = ifelse(is.na(LISA_class), "no data", LISA_class)) %>%
    mutate(LISA_class = factor(LISA_class, levels = all_lisa_levels))
  
  map_lisa_mainland <- map_lisa %>% 
    st_make_valid() %>% 
    st_crop(crop_box)
  
  # 补全空多边形，强制渲染全部 6 个色块
  missing_levels <- setdiff(all_lisa_levels, unique(map_lisa_mainland$LISA_class))
  if (length(missing_levels) > 0) {
    empty_sf <- tibble(
      name = paste0("dummy_", missing_levels),
      LISA_class = factor(missing_levels, levels = all_lisa_levels),
      geometry = st_sfc(lapply(seq_along(missing_levels), function(x) st_polygon()), crs = st_crs(map_lisa_mainland))
    ) %>% st_as_sf()
    
    map_lisa_mainland <- bind_rows(map_lisa_mainland, empty_sf)
  }
  
  sub_title_text <- paste0(tag_letter, "   Spatial Clustering of Class B Notifiable Infectious Diseases, ", target_year)
  
  p_main <- ggplot() +
    geom_sf(data = china_mainland, color = "grey75", linewidth = 0.35) +
    geom_sf(data = map_lisa_mainland, aes(fill = LISA_class), color = NA) +
    scale_fill_manual(
      values = lisa_palette,
      name = "LISA analysis",
      limits = all_lisa_levels,
      drop = FALSE,
      guide = guide_legend(
        keywidth = unit(0.35, "cm"),
        keyheight = unit(0.26, "cm"),
        byrow = TRUE,
        override.aes = list(
          color = "grey40",
          linewidth = 0.35,
          fill = lisa_palette
        )
      )
    ) +
    geom_sf(data = map_lisa_mainland, fill = NA, color = "#4e4e4e", linewidth = 0.35) +
    coord_sf(ylim = c(19.21169, 53.56327)) +
    theme_void() +
    # 微调坐标与字号：避免压到北部边界
    annotate(
      "text", 
      x = 80, y = 52.6, 
      label = moran_label, 
      size = 2.8,
      hjust = 0,
      color = "grey20"
    ) +
    labs(title = sub_title_text) +
    theme(
      plot.title = element_text(size = 10, face = "bold", hjust = 0, margin = margin(t = 2, b = 4)),
      legend.position = c(0.03, 0.01),
      legend.justification = c("left", "bottom"),
      legend.background = element_rect(fill = alpha("white", 0.6), colour = NA),
      legend.title = element_text(face = "bold", size = 8.5),
      legend.text = element_text(size = 7.5),
      legend.spacing.y = unit(0.01, "cm"),
      plot.margin = margin(t = 2, r = 4, b = 2, l = 4, unit = "mm")
    )
  
  scs <- build_scs(map_lisa, "LISA_class", lisa_palette)
  
  p_final <- p_main +
    annotation_scale(
      location = "bl",
      text_cex = 0.8,
      width_hint = 0.12,
      tick_height = 0.5,
      style = "ticks",
      unit_category = "metric",
      pad_x = unit(4.0, "cm"),
      pad_y = unit(0.18, "cm")
    ) +
    annotation_north_arrow(
      location = "tl",
      which_north = "true",
      style = north_arrow_fancy_orienteering(text_size = 7.5),
      height = unit(1.0, "cm"),
      width = unit(1.0, "cm"),
      pad_x = unit(0.1, "cm"),
      pad_y = unit(0.2, "cm")
    ) +
    inset_element(scs, left = 0.82, bottom = 0.0, right = 0.99, top = 0.32)
  
  return(p_final)
}


# ==============================================================================
# 6. 生成 6 张独立子图
# ==============================================================================
p_inc_2005 <- build_incidence_plot(2005, "A")
p_inc_2019 <- build_incidence_plot(2019, "B")
p_inc_2024 <- build_incidence_plot(2024, "C")

p_lisa_2005 <- build_lisa_plot(2005, "D")
p_lisa_2019 <- build_lisa_plot(2019, "E")
p_lisa_2024 <- build_lisa_plot(2024, "F")


# ==============================================================================
# 7. 组合拼图 (2 行 3 列)
# ==============================================================================
combined_figure <- wrap_plots(
  p_inc_2005,  p_inc_2019,  p_inc_2024,
  p_lisa_2005, p_lisa_2019, p_lisa_2024,
  ncol = 3,
  nrow = 2,
  heights = c(1, 1)
) & 
theme(
  plot.margin = margin(t = 2, r = 2, b = 2, l = 2, unit = "mm")
)


# ==============================================================================
# 8. 导出标准矢量 PDF
# ==============================================================================
# 矢量 PDF (完全保持比例尺、文字、线条的原生舒适尺寸，用于投稿或在 AI 中另存)
ggsave(
  filename = output_file("figure1_maps.pdf"),
  plot = combined_figure,
  useDingbats = FALSE,
  width = 15,
  height = 8.2,
  units = "in",
  bg = "white"
)
