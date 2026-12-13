library(tidyverse)
library(ggbump)
library(ggtext)
library(RColorBrewer)
library(dlookr)

incidence_data <- read_csv(input_file("regional_rates_2005_2019_2024.csv"), show_col_types = FALSE)

rank_data <- incidence_data %>% 
  filter( !disease_EN %in% c("Total","Schistosomiasis","Neonatal Tetanus"),
          region_EN == "National") %>% 
  mutate(
    transmission_group = case_when(
      
      disease_EN %in% c(
        "Pulmonary Tuberculosis",       # 肺结核
        "Measles",                      # 麻疹
        "Pertussis",                    # 百日咳
        "Scarlet Fever",                # 猩红热
        "Meningococcal Meningitis"      # 流脑
      ) ~ "Respiratory",
      
      
      disease_EN %in% c(
        "Hepatitis A",                  # 甲肝
        "Hepatitis E",                  # 戊肝
        "Typhoid and Paratyphoid Fever",# 伤寒副伤寒
        "Dysentery"                    # 痢疾
      ) ~ "Fecal-Oral",
      
      disease_EN %in% c(
        "AIDS",                         # 艾滋病
        "Syphilis",                     # 梅毒
        "Gonorrhea",                    # 淋病
        "Hepatitis B",                  # 乙肝
        "Hepatitis C"                  # 丙肝
      ) ~ "Sexual and Blood-borne",
      
      disease_EN %in% c(
        "Dengue Fever",                 # 登革热
        "Malaria",                      # 疟疾
        "Japanese Encephalitis"         # 乙脑
      ) ~ "Vector-borne",
      
      disease_EN %in% c(
        "Brucellosis",                  # 布病
        "Rabies",                       # 狂犬病
        "Hemorrhagic Fever",            # 出血热
        "Anthrax",                      # 炭疽
        "Leptospirosis"
      ) ~ "Zoonotic",
      
      TRUE ~ "Uncategorized"
    ))


unique(rank_data$transmission_group)


#生成长格式计算每年排名
rank_data_long <- rank_data %>% 
  group_by(time) %>%
  arrange(desc(incidence_rate)) %>%
  mutate(rank = row_number()) %>%
  ungroup()

#生成宽格式计算每年百分改变
rank_data_wider <- rank_data_long %>%
  pivot_wider(id_cols = c(disease_EN,transmission_group),
              names_from = c(time),
              values_from = c(incidence_rate,mortality_rate,rank)) 

colnames(rank_data_wider)


# --- 3. 计算百分比变化 ---
change_data_calculated <- rank_data_wider %>%
  mutate(

    #2019-2005之间的改变
    pct_change_incidence_rate_2019 = case_when(
      incidence_rate_2005 == 0 & incidence_rate_2019 > 0 ~ 100,
      incidence_rate_2005 == 0 ~ 0,
      TRUE ~ ((incidence_rate_2019 - incidence_rate_2005) / incidence_rate_2005) * 100
    ),

    #2024-2019之间的改变
    pct_change_incidence_rate_2024 = case_when(
      incidence_rate_2019 == 0 & incidence_rate_2024 > 0 ~ 100,
      incidence_rate_2019 == 0 ~ 0,
      TRUE ~ ((incidence_rate_2024 - incidence_rate_2019) / incidence_rate_2019) * 100
    ),
    
    #2024-2005之间的改变
    pct_change_incidence_rate_2024_2005 = case_when(
      incidence_rate_2005 == 0 & incidence_rate_2024 > 0 ~ 100,
      incidence_rate_2005 == 0 ~ 0,
      TRUE ~ ((incidence_rate_2024 - incidence_rate_2005) / incidence_rate_2005) * 100
    )
  ) %>%
  mutate(
    rank_change_type_2019 = case_when(
      rank_2019 < rank_2005 ~ "up",
      rank_2019 > rank_2005 ~ "down",
      TRUE~ "no change" ),

    rank_change_type_2024 = case_when(
      rank_2024 < rank_2019 ~ "up",
      rank_2024 > rank_2019 ~ "down",
      TRUE~ "no change" 
    )
  )


# 定义颜色板
my_color_palette <- c(
  "Sexual and Blood-borne" = "#F8766D", 
  "Fecal-Oral" = "#7CAE00",   
  "Vector-borne" = "#FFB600",            
  "Respiratory" = "#C77CFF",             
  "Zoonotic" = "#1F77a1"
)

# 定义线型板
my_linetype_palette <- c(
  "up" = "solid",  
  "down" = "dashed",
  "no change" = "dashed"
)


# 1. 定义 X 轴的坐标位置 (控制列与列之间的距离)
pos_2005  <- 0     # 2005 右边缘
pos_2019  <- 4    # 2019 左边缘
pos_pct_1 <- 14.4  # 变化率1 左边缘 (紧挨着2019)
pos_2024  <- 19  # 2024 左边缘
pos_pct_2 <- 26.3    # 变化率2 左边缘 (紧挨着2024)
pos_pct_3 <- 29.55


# 2. 生成 ranked_data_final (用于绘制标签框)
# 这一步非常重要：它把 "transmission_group" 确保留在数据里，并添加 "x_pos"

ranked_data_final <- rank_data_long %>%
  # 确保包含分组信息
  mutate(
    x_pos = case_when(
      time == 2005 ~ pos_2005,
      time == 2019 ~ pos_2019,
      time == 2024 ~ pos_2024
    )
  )

# 3. 生成 segment_05_19 (第一段连线数据)
segment_05_19 <- change_data_calculated %>%
  select(disease_EN, transmission_group, rank_2005, rank_2019, rank_change_type_2019) %>%
  mutate(
    x_start = pos_2005,
    x_end = pos_2019
  )

# 4. 生成 segment_19_24 (第二段连线数据)
segment_19_24 <- change_data_calculated %>%
  select(disease_EN, transmission_group, rank_2019, rank_2024, rank_change_type_2024) %>%   
  mutate(
    x_start = pos_pct_1,
    x_end = pos_2024
  )

# 5. 生成标题数据
title_data <- data.frame(
  x = c(pos_2005, pos_2019, pos_pct_1,pos_2024, pos_pct_2,pos_pct_3),
  y = -1, # 负数让标题显示在 Rank 1 的上方
  label = c("Disease 2005", "Disease 2019",
            "Percentage change in\nincidence per 100000\n(2005-2019)", 
            "Disease 2024",
            "Percentage change in\nincidence per 100000\n(2019-2024)",
            "Percentage change in\nincidence per 100000\n(2005-2024)"),
  hjust_val = c(1, 0, 1, 0, 0, 0),
  x_nudge = c(0, 0, 0, 0, 0, 1)
)


# ==============================================================================
# 3. 开始绘图
# ==============================================================================

p_final <- ggplot() +
  
  # --- 1. 第一段连线 (2005-2019) ---
  geom_segment(data = segment_05_19,
               aes(x = x_start, xend = x_end, 
                   y = rank_2005, yend = rank_2019,
                   color = transmission_group, 
                   linetype = rank_change_type_2019),
               size = 0.8, alpha = 0.7) +
  
  # --- 2. 第二段连线 (2019-2024) ---
  geom_segment(data = segment_19_24,
               aes(x = x_start, xend = x_end, 
                   y = rank_2019, yend = rank_2024,
                   color = transmission_group, 
                   linetype = rank_change_type_2024),
               size = 0.8, alpha = 0.7) +
  
  # --- 3. 2005年 标签框 ---
  geom_textbox(
    data = ranked_data_final %>% filter(time == 2005),
    aes(x = x_pos, y = rank, 
        label = paste0(rank, "\\. ", disease_EN, " (", round(incidence_rate, 2), ")"),
        fill = transmission_group),
    hjust = 1, # 右对齐
    width = unit(7, "cm"),
    height = unit(0.8, "cm"),
    size = 9,
    fontface = "bold", 
    color = "black",
    box.size = 0.2, 
    box.r = unit(0, "pt"),
    halign = 0, 
    valign = 0.5,
    key_glyph = "polygon"
  ) +
  
  # --- 4. 2019年 标签框 ---
  geom_textbox(
    data = ranked_data_final %>% filter(time == 2019),
    aes(x = x_pos, y = rank, 
        label = paste0(rank, "\\. ", disease_EN, " (", round(incidence_rate, 2), ")"),
        fill = transmission_group),
    hjust = 0,
    width = unit(7, "cm"),
    height = unit(0.8, "cm"),
    size = 9,
    fontface = "bold",
    color = "black", 
    box.size = 0.2, 
    box.r = unit(0, "pt"),
    halign = 0,
    valign = 0.5,
    key_glyph = "polygon"
  ) +
  
  # --- 6. 统计数据列 1: 2005-2019 变化率 (对应 2019 的排名位置) ---
  geom_textbox(
    data = change_data_calculated,
    aes(x = pos_pct_1, y = rank_2019, # 让它跟 2019 的排名对齐
        label = paste0(round(pct_change_incidence_rate_2019, 1), "%"),
        fill = transmission_group),
    hjust = 1,
    width = unit(3, "cm"), 
    height = unit(0.8, "cm"),
    size = 9,
    fontface = "bold",
    color = "black", 
    box.size = 0.2, 
    box.r = unit(0, "pt"),
    halign = 0.5,
    valign = 0.5,
    key_glyph = "polygon"
  )+
  
  # --- 5. 2024年 标签框 ---
  geom_textbox(
    data = ranked_data_final %>% filter(time == 2024),
    aes(x = x_pos, y = rank, 
        label = paste0(rank, "\\. ", disease_EN, " (", round(incidence_rate, 2), ")"),
        fill = transmission_group),
    hjust = 0,#左对齐
    width = unit(7, "cm"),
    height = unit(0.8, "cm"),
    size = 9,
    fontface = "bold",
    color = "black",
    box.size = 0.2, 
    box.r = unit(0, "pt"),
    halign = 0,
    valign = 0.5,
    key_glyph = "polygon"
  ) +
  
  
  # --- 7. 统计数据列 2: 2019-2024 变化率 (对应 2024 的排名位置) ---
  # 注意：这里 y 用 rank_2024 对齐，这样视觉上更顺畅
  geom_textbox(
    data = change_data_calculated,
    aes(x = pos_pct_2, y = rank_2024, 
        label = paste0(round(pct_change_incidence_rate_2024, 1), "%"),
        fill = transmission_group),
    hjust = 0,
    width = unit(3, "cm"), 
    height = unit(0.8, "cm"),
    size = 9,
    fontface = "bold",
    color = "black",
    box.size = 0.2,
    box.r = unit(0, "pt"),
    halign = 0.5, 
    valign = 0.5,
    key_glyph = "polygon"
  ) +
  
  # --- 8. 统计数据列 2: 2024-2005 变化率 (对应 2024 的排名位置) ---
  # 注意：这里 y 用 rank_2024 对齐，这样视觉上更顺畅
  geom_textbox(
    data = change_data_calculated,
    aes(x = pos_pct_3, y = rank_2024, 
        label = paste0(round(pct_change_incidence_rate_2024_2005, 1), "%"),
        fill = transmission_group),
    hjust = 0,
    width = unit(3, "cm"), 
    height = unit(0.8, "cm"),
    size = 9,
    fontface = "bold", 
    color = "black",
    box.size = 0.2,
    box.r = unit(0, "pt"),
    halign = 0.5, 
    valign = 0.5,
    key_glyph = "polygon"
  ) +
  # --- 8. 顶部标题 ---
  geom_text(data = title_data, 
            aes(x = x, y = y, label = label, hjust = hjust_val,nudge_x = x_nudge),
            fontface = "bold", size = 9,lineheight = 0.7) +
  
  # --- 9. 标尺与主题设置 ---
  scale_y_reverse(breaks = 1:max(rank_data_long$rank)) + # 翻转Y轴，Rank 1 在最上面
  scale_color_manual(values = my_color_palette) +
  scale_fill_manual(values = scales::alpha(my_color_palette, 0.6)) +
  
  scale_linetype_manual(values = my_linetype_palette, guide = "none") +
  
  coord_cartesian(clip = "off") + # 允许绘图超出边界
  
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = 26),
    plot.margin = margin(2, 4, 1, 8, "cm"),
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank()
  ) +
  guides(
    fill = guide_legend(title = "", nrow = 1, byrow = TRUE),
    color = guide_legend(title = "", nrow = 1, byrow = TRUE)
  )

# 打印预览
ggsave(output_file("figure2_rank_changes.tiff"),
       plot = p_final,
       width = 17.7,  # 宽度增加
       height = 12, 
       dpi = 300)

