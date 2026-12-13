library(tidyverse)
library(ggalluvial)
library(RColorBrewer)

jp_data <- read_tsv(input_file("joinpoint", "incidence_aapc.tsv"), show_col_types = FALSE)

colnames(jp_data)
unique(jp_data$"AAPC Index")

aapc_data_clean <- jp_data %>%
  rename(
    disease         = Disease,
    joinpoint_model = `Joinpoint Model`,
    aapc_index      = `AAPC Index`,
    start_year      = `Start Obs`,   # 流行病学时间序列通常是年份
    end_year        = `End Obs`,
    aapc            = AAPC,
    aapc_ci_low     = `AAPC C.I. Low`,
    aapc_ci_high    = `AAPC C.I. High`,
    is_significant  = `Statistically Significant (0=No  1=Yes)`,
    test_statistic  = `Test Statistic`
  )

unique(aapc_data_clean$aapc_index)

aapce_data <- aapc_data_clean %>%
   filter(aapc_index == "Full Range",
          !disease %in% c("Schistosomiasis","Neonatal Tetanus"))


merg_data <- aapce_data %>% 
  mutate(across(c("aapc","aapc_ci_low","aapc_ci_high"),~round(.,2)))%>% 
  mutate(
    patterns = case_when(
      aapc > 0 & aapc_ci_low > 0 ~ "increasing",
      aapc < 0 & aapc_ci_high < 0 ~ "decreasing",
      TRUE ~ "stable"
    )) %>% 
  mutate(disease = ifelse(patterns %in% c("increasing","decreasing"),
                       paste0(disease,"*"),
                       disease)) %>% select(disease,aapc,aapc_ci_low,aapc_ci_high,patterns)


# 第一步：创建一个自定义的排序列表
# 逻辑：先按 Pattern 分组 (Decreasing -> Stable -> Increasing)，组内按 aapc (AAPC数值) 排序
ordered_diseases <- merg_data %>%
  select(disease, patterns, aapc) %>%
  distinct() %>%
  mutate(pattern_rank = case_when(
    patterns == "decreasing" ~ 3,  # 1代表最底层
    patterns == "stable"     ~ 2,  # 2代表中间层
    patterns == "increasing" ~ 1   # 3代表最顶层
  )) %>%
  arrange(pattern_rank, aapc) %>%   # 排序：先按层级，再按数值
  pull(disease)                     # 提取排序后的疾病名称列表


# =============================================================================
# 参数设置
# =============================================================================
library(tidyverse)
library(ggalluvial)

plot_width <- 10
plot_height <- 8
axis_order <- c("Pattern", "disease")
plot_font <- "Helvetica"
sankey_text_size <- 4

# =============================================================================
# 数据准备
# =============================================================================
dfForLodes <- merg_data %>%
  count(Pattern = patterns, disease = disease, name = "Freq") %>%
  mutate(Pattern = factor(Pattern, levels = c("decreasing", "stable", "increasing"))) %>%
  mutate(disease = factor(disease, levels = ordered_diseases)) %>% 
  mutate(unique_id = paste(Pattern, disease, sep = "_")) 

# =============================================================================
# 转换为桑基图格式
# =============================================================================
aapc_labels <- merg_data %>%
  select(disease, aapc, aapc_ci_low, aapc_ci_high) %>%
  distinct() %>%
  mutate(AAPC_label = sprintf("%.1f (%.1f to %.1f)", aapc, aapc_ci_low, aapc_ci_high))

sankeyData <- dfForLodes %>%
  mutate(axis = "Pattern",
         stratum = as.character(Pattern),
         alluvium = unique_id) %>%
  select(Freq, alluvium, axis, stratum, Pattern, disease) %>%
  bind_rows(
    dfForLodes %>%
      arrange(disease) %>% 
      mutate(axis = "disease",
             stratum = as.character(disease),
             alluvium = unique_id) %>%
      select(Freq, alluvium, axis, stratum, Pattern, disease)
  ) %>%
  left_join(aapc_labels, by = c("stratum" = "disease"))

# =============================================================================
# 插入间隔节点函数
# =============================================================================
insert_spacer_nodes_discrete <- function(d) {
  d <- as_tibble(d)
  new_lvl <- list()
  
  for (ax in unique(d$axis)) {
    if (ax == "Pattern") {
      old <- c("decreasing", "stable", "increasing")
      old <- old[old %in% unique(filter(d, axis == ax) %>% pull(stratum))]
    } else {
      old <- filter(d, axis == ax) %>% pull(stratum) %>% unique()
    }
    
    nm   <- paste0("spacer_", ax, "_", seq_along(old)[-length(old)])
    ord  <- character(0)
    ord[2 * (seq_along(old) - 1) + 1] <- old
    ord[2 * seq_along(nm)]            <- nm
    
    if (length(nm)) {
      spacer_rows <- map_df(nm, function(spacer_name) {
        tibble(
          Freq     = 0.1,
          alluvium = spacer_name,
          axis     = ax,
          stratum  = spacer_name,
          AAPC_label = NA_character_,
          Pattern = NA_character_,
          disease = NA_character_
        )
      })
      d <- bind_rows(d, spacer_rows)
    }
    new_lvl[[ax]] <- ord
  }
  
  all_levels <- unlist(new_lvl)
  d$stratum <- factor(d$stratum, levels = all_levels)
  d
}

sankeyData <- insert_spacer_nodes_discrete(sankeyData)

# =============================================================================
# 🌟 颜色配置 (核心美化区：精确映射莫兰迪冷色调)
# =============================================================================
# 1. 左侧起点与流带的语义配色字典
pattern_colors_map <- c(
  "decreasing" = "#3B6291", # 冷钢蓝 (对应低低聚集区/发病率下降)
  "stable"     = "#A6B1B9", # 蓝灰色 (对应不显著区域/平稳过渡)
  "increasing" = "#A94F52"  # 莫兰迪红 (对应高高聚集区/发病率上升危险)
)

# 2. 右侧所有疾病节点统一为深石墨灰，去除彩虹色视觉干扰
disease_colors_df <- dfForLodes %>%
  distinct(disease, Pattern) %>%
  mutate(color = pattern_colors_map[as.character(Pattern)])

disease_colors_map <- setNames(disease_colors_df$color, as.character(disease_colors_df$disease))

# 3. 透明间隔层颜色
spacer_strata <- grep("spacer_", unique(sankeyData$stratum), value = TRUE)
spacer_colors <- setNames(rep("transparent", length(spacer_strata)), spacer_strata)

# 4. 合并所有映射
nodeColors <- c(pattern_colors_map, disease_colors_map, spacer_colors)

sankeyData <- sankeyData %>%
  mutate(axis = factor(axis, levels = axis_order)) %>%
  mutate(node_color = nodeColors[as.character(stratum)]) %>%
  mutate(flow_color = case_when(
    !is.na(Pattern) ~ pattern_colors_map[as.character(Pattern)],
    TRUE ~ "transparent"
  ))

# =============================================================================
# 提取stratum层的坐标信息
# =============================================================================
stratum_data <- layer_data(
  ggplot(sankeyData, aes(x = axis, stratum = stratum, alluvium = alluvium, y = Freq)) +
    geom_stratum(width = 0.05),
  1
)

disease_positions <- stratum_data %>%
  filter(x == 2) %>%
  select(stratum, y, ymin, ymax) %>%
  mutate(y_center = (ymin + ymax) / 2) %>%
  left_join(
    sankeyData %>% 
      filter(axis == "disease", !is.na(AAPC_label)) %>%
      distinct(stratum, AAPC_label),
    by = "stratum"
  ) %>%
  filter(!is.na(AAPC_label))

# =============================================================================
# 图形绘制
# =============================================================================
base_theme <- theme(text = element_text(family = plot_font, face = "bold"),
                    plot.margin = unit(c(0, 0, 0, 0), "cm"))

sankeyPlot <- ggplot(sankeyData,
                     aes(x = axis, stratum = stratum, alluvium = alluvium,
                         y = Freq, label = stratum)) +
  geom_stratum(aes(fill = node_color), color = NA, width = 0.05) +
  
  # 🌟 调整：将 alpha(透明度) 设置为 0.45，形成高级半透明水彩玻璃质感
  geom_flow(aes(fill = flow_color), alpha = 0.45, width = 0.05,
            knot.pos = 0.3, color = "transparent") +
  
  geom_text(stat = "stratum",
            data = function(x) filter(x, axis == "Pattern"),
            aes(label = ifelse(grepl("spacer_", as.character(after_stat(stratum))), "",
                               as.character(after_stat(stratum)))),
            hjust = 1, nudge_x = -0.03,
            size = sankey_text_size, family = plot_font, fontface = "bold") +
  
  geom_text(stat = "stratum",
            data = function(x) filter(x, axis == "disease"),
            aes(label = ifelse(grepl("spacer_", as.character(after_stat(stratum))), "",
                               as.character(after_stat(stratum)))),
            hjust = 0, nudge_x = 0.03,
            size = sankey_text_size, family = plot_font, fontface = "bold") +
  
  geom_text(data = disease_positions,
            aes(x = 2.5, y = y_center, label = AAPC_label),
            inherit.aes = FALSE,
            hjust = 0, 
            size = sankey_text_size - 0.5,
            family = plot_font, 
            fontface = "plain",
            color = "black") +
  
  scale_x_discrete(expand = c(0.2, 0.7)) +
  scale_fill_identity() +
  guides(fill = "none") +
  theme_void() +
  base_theme +
  labs(x = "") +
  theme(axis.title.x = element_text(margin = margin(t = 6), size = 16, 
                                    family = plot_font, face = "bold"))

print(sankeyPlot)

# 保存图形
ggsave(output_file("figure3c_aapc.pdf"),
       plot = sankeyPlot,
       width = 15,  # 宽度增加
       height = 9, 
       units = "in")


