
library(tidyverse)
library(RColorBrewer)
library(circlize)
library(ComplexHeatmap)
library(classInt)
library(grid)
# 读取发病率数据
incidence_data <- read_csv(input_file("national_annual_2005_2024.csv"), show_col_types = FALSE)


trans_data <- incidence_data %>% 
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

unique(trans_data$transmission_group)


##将长名称改为缩写

all_data_cleaned <- trans_data %>%
  mutate(
    disease_EN = case_when(
      disease_EN == "Typhoid and Paratyphoid Fever" ~ "TPF",
      disease_EN == "Hemorrhagic Fever" ~ "Hemorrhagic F.",
      disease_EN == "Schistosomiasis" ~ "Schisto.",
      disease_EN == "Scarlet Fever" ~ "Scarlet F.",
      disease_EN == "Pulmonary Tuberculosis" ~ "PTB",
      disease_EN == "Neonatal Tetanus" ~ "N. Tetanus",
      disease_EN == "Meningococcal Meningitis" ~ "Men. Meningitis",
      disease_EN == "Japanese Encephalitis" ~ "JE",
      disease_EN == "Hepatitis A" ~ "Hep A",
      disease_EN == "Hepatitis B" ~ "Hep B",
      disease_EN == "Hepatitis C" ~ "Hep C",
      disease_EN == "Hepatitis E" ~ "Hep E",
      disease_EN == "Dengue Fever" ~ "Dengue",
      
      # --- 保持其他名称不变 ---
      TRUE ~ disease_EN
    )
  )

unique(all_data_cleaned$disease_EN)



# 创建发病率矩阵 -----------------------------------------------------------------
# 2b. 创建 发病率矩阵 (宽格式)
data_mat <- all_data_cleaned %>%
  select(disease_EN, time, incidence_rate) %>%
  distinct(disease_EN, time, .keep_all = TRUE) %>% 
  distinct(disease_EN, time, .keep_all = TRUE) %>% 
  pivot_wider(
    names_from = time, 
    values_from = incidence_rate
  ) %>%
  as.data.frame() %>% 
  tibble::column_to_rownames("disease_EN") %>%
  as.matrix()


# 2c. 创建 疾病分类的 排序因子
disease_EN_classification_df <- all_data_cleaned %>%
  distinct(disease_EN, transmission_group)

disease_EN_factors_raw <- disease_EN_classification_df %>%
  arrange(transmission_group, disease_EN) %>% 
  pull(transmission_group, name = disease_EN) %>% 
  factor(., levels = unique(.))

# 2d. 确保矩阵和因子对齐，并移除“全-NA”的行
data_mat_ordered_raw <- data_mat[names(disease_EN_factors_raw), , drop = FALSE]

# 找到那些所有年份 (所有列) 都是 NA 的行
all_na_rows <- which(rowSums(is.na(data_mat_ordered_raw)) == ncol(data_mat_ordered_raw))

if(length(all_na_rows) > 0) {
  cat(paste("--- 警告: 移除了", length(all_na_rows), "种'全-NA'的疾病: ---\n"))
  cat(paste(rownames(data_mat_ordered_raw)[all_na_rows], collapse = "\n"))
  cat("\n---\n")

  # 从矩阵中移除这些行
  data_mat_ordered <- data_mat_ordered_raw[-all_na_rows, , drop = FALSE]
  
  # 也从因子中移除这些疾病
  disease_EN_factors <- disease_EN_factors_raw[-all_na_rows]
  # 重新应用因子以删除未使用的级别 (drop unused levels)
  disease_EN_factors <- factor(disease_EN_factors, levels = unique(disease_EN_factors))
  
} else {
  cat("--- 检查完毕: 没有'全-NA'的疾病行。---\n")
  data_mat_ordered <- data_mat_ordered_raw
  disease_EN_factors <- disease_EN_factors_raw
}

data_mat_ordered <- data_mat_ordered[, order(as.numeric(colnames(data_mat_ordered)))]


#设置颜色分割点

# 我们想要将数据分为9组
summary(all_data_cleaned$incidence_rate)

num_classes <- 9
data_to_classify <- all_data_cleaned$incidence_rate
jenks_breaks <- classIntervals(data_to_classify, n = num_classes, style = "jenks")
print(jenks_breaks)
# 将计算出的断点提取到一个向量中
jenks_values <- jenks_breaks$brks

print(jenks_values)


# 画图 ----------------------------------------------------------------------
# 1e. 手动设置颜色代表的数值范围 (来自您的代码)
manual_breaks <- c(0, 1.8, 5.8, 12.5, 23.6, 35.6, 47.7, 65.6, 75.5, 96.8)
manual_colors <- c("#c4e7ed","#fee5d2","#edd3d2","#fbc3c3",
                   "#f59394","#f27d81","#f15c5c","#ee322e",
                   "#ce1f26","#a41d20")

col_fun_heatmap <- colorRamp2(
  breaks = manual_breaks,
  colors = manual_colors
)


# 1f. 设置分类颜色
categories <- unique(disease_EN_factors)

category_colors <- c("#4DAF4A", "#377EB8","#FF7F00",
                     "#E41A1C","#17BECF","#9467bd")

names(category_colors) <- categories




pdf(output_file("figure3a_incidence.pdf"),
    height = 12,
    width=12
)

circos.clear()

# 2a. 设置参数 (使用您的 "开口" 方案)
n_sectors <- length(disease_EN_factors)
n_years <- ncol(data_mat_ordered)
year_labels <- colnames(data_mat_ordered)

gap_degree <- 18 # (开口大小)
gap.degree_vector <- c(rep(0, n_sectors - 1), gap_degree) # (在最后一个扇区后开口)

circos.par(
  start.degree = 90,
  track.margin = c(0,0),
  gap.degree = gap.degree_vector,
  cell.padding = c(0, 0, 0, 0)
)

# 2b. 初始化因子和扇区
init_factor <- factor(
  names(disease_EN_factors), 
  levels = names(disease_EN_factors)
)
circos.initialize(
  factors = init_factor, 
  xlim = c(0, 1)
)

circos.track(
  ylim = c(0, 1), 
  track.height = 0.1,
  bg.border = NA, 
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    circos.text(
      x = 0.5, y = 0.5, 
      labels = disease_name,
      facing = "inside", 
      niceFacing = TRUE,    
      adj = c(0.5, 0.5), 
      cex = 1.2           
    )
  }
)



# 2d. 轨道2：分类环
circos.track(
  ylim = c(0, 1), 
  track.margin = c(0.02, 0),
  track.height = 0.02, 
  bg.border = NA,
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    classification_name <- as.character(disease_EN_factors[disease_name])
    col <- category_colors[classification_name]
    circos.rect(
      xleft = 0, ybottom = 0, xright = 1, ytop = 1,
      col = col, border = NA 
    )
  }
)

# 2e. 轨道3：热图）
circos.track(
  ylim = c(0, n_years), 
  track.height = 0.65,
  bg.border = NA,
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    incidence_vector <- data_mat_ordered[disease_name, ]
    colors <- col_fun_heatmap(incidence_vector)
    
    # 绘制热图矩形
    for(i in 1:n_years) {
      circos.rect(
        xleft = 0, xright = 1, ybottom = i - 1, ytop = i,
        col = colors[i], border =  "black"
      )
    }
    
  }
)




# --- 在最后一个扇区的右侧添加列名 (年份) ---

circos.track(
  # 关键：这不是一个新轨道。
  # 它是 "重新打开" 刚刚绘制的上一个轨道 (即您的 "轨道3：热图")
  track.index = get.current.track.index(), 
  
  # 不绘制此轨道的背景边框
  bg.border = NA, 
  
  # 定义一个函数，该函数将在 *每个扇区* (Sector) 内部运行
  panel.fun = function(x, y){
    
    if(CELL_META$sector.numeric.index == length(levels(init_factor))) { 
      
      # --- 2. 准备坐标 ---
      cn <- colnames(data_mat_ordered) 
      
      n <- length(cn) 
      
      # 计算轨道中 *每个* 单元格 (年份) 的高度。
      # (例如: (16 - 0) / 16 = 1)
      cell_height <- (CELL_META$cell.ylim[2] - CELL_META$cell.ylim[1]) / n 
      
      # 计算 *每个* 单元格 (年份) 的中心 Y 坐标
      # (例如: 0.5, 1.5, 2.5, ... , 15.5)
      y_coords <- seq(CELL_META$cell.ylim[1] + cell_height / 2, 
                      CELL_META$cell.ylim[2] - cell_height / 2, 
                      length.out = n)
      
      # --- 3. 绘制刻度线 (小黑线) ---
      
      # 循环遍历每一年
      for (i in 1:n) { 
        # 绘制一条线
        circos.lines( 
          # X坐标：从扇区的右边缘 (x=1) 开始...
          # ...并向外延伸 1 毫米 (进入 "开口" 区域)
          c(CELL_META$cell.xlim[2], CELL_META$cell.xlim[2] + convert_x(1.5, "mm")), 
          
          # Y坐标：在当前年份单元格的中心 Y 坐标处
          c(y_coords[i], y_coords[i]), 
          
          # 设置线的颜色和宽度
          col = "black", 
          lwd = 0.4
        ) 
      } 
      
      circos.text( 
        # X坐标：在扇区右边缘之外 1.45 毫米处
        # (这比 1 毫米的线稍远，以留出空隙)
        rep(CELL_META$cell.xlim[2], n) + convert_x(1.5, "mm"), 
        
        # Y坐标：每个年份单元格的中心
        y_coords, 
        
        # cex: 字体大小; adj: 对齐方式 (0=左对齐, 0.5=垂直居中)
        cex = 0.9, 
        adj = c(0, 0.5), 
        
        # 要绘制的文本内容 (即 "2004", "2005", ...)
        cn, 
        facing = "inside" 
      ) 
      
      
      circos.text(
        x = CELL_META$cell.xlim[2], y = n_years + 1,
        labels = "Year",
        facing = "inside", cex = 0.9, font = 2, adj = c(0, 0.5)
      )
      
    } 
  })


# 2d. 轨道4：内部分类环
circos.track(
  ylim = c(0, 1), 
  track.height = 0.01, 
  bg.border = NA,
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    classification_name <- as.character(disease_EN_factors[disease_name])
    col <- category_colors[classification_name]
    circos.rect(
      xleft = 0, ybottom = 0, xright = 1, ytop = 1,
      col = col, border = NA 
    )
  }
)

# (这会在中心 "画中画")
par(new = TRUE)

par(mar = c(0, 0, 0, 0)) 

par(fig = c(0.4, 0.6, 0.4, 0.6), new = TRUE)

# 3. 获取图例的 6 个扇区 (breaks) 和 6 种颜色
legend_factors <- factor(manual_breaks, levels = manual_breaks)

gap_degree <- 30
gap.degree_vector2 <- c(rep(0, length(legend_factors) - 1), gap_degree) # (在最后一个扇区后开口)

# 4. 在这个 *新的小区域* 中绘制一个 *全新的* 6 扇区图
circos.clear() # (这只会清除 *新* 图的参数)
circos.par(
  start.degree = 60, 
  gap.degree = gap.degree_vector2,   
  track.margin = c(0,0),
  cell.padding = c(0, 0, 0, 0)  # <-- 真正的修正
)

circos.initialize(factors = legend_factors, xlim = c(0, 1))


# 5. (图例轨道 1: 绘制色块和标签)
circos.track(
  ylim = c(0, 1), 
  track.height = 0.2, 
  bg.border = NA,
  panel.fun = function(x, y) {
    sector_name <- get.cell.meta.data("sector.index")
    color_index <- which(manual_breaks == sector_name)
    
    # 1. 绘制色块 (不变)
    circos.rect(0, 0, 1, 1, 
                col = manual_colors[color_index], 
                border = NA)
    
    # 默认标签就是 sector_name (比如 "1e-10")
    display_label <- sector_name
    
    # 判断：如果数值等于 1e-10，强制把标签改成 "0" (或者 ">0")
    # 使用 as.numeric 防止字符串格式不同导致的匹配失败
    if(as.numeric(sector_name) == 1e-10) {
      display_label <- "0" 
    }
    
    # 2. 绘制标签 (注意：labels 参数改成用 display_label)
    circos.text(0, y = 0 - convert_y(3, "mm"), 
                labels = display_label,  # <--- 这里用了新变量
                facing = "clockwise", niceFacing = TRUE, cex = 0.8)
    
    
    # 3. 检查这是否是第一个扇区 (添加 "Legend" 标题)
    first_sector_name <- levels(legend_factors)[1]
    
    if(sector_name == first_sector_name) {
      circos.text(
        x = 0, 
        y = 0.5, 
        labels = "Legend",
        facing = "inside", 
        cex = 0.75, 
        font = 2, 
        adj = c(1, 0.5) 
      )
    }
  }
)


grid.text(
  label = "incidence\n(per 100000)", # 您的新标题
  x = 0.5, 
  y = 0.5,
  gp = gpar(cex = 0.8, fontface = "bold") # (调小一点字体以适应)
)

circos.clear()
dev.off()




######绘制死亡率热图

colnames(all_data_cleaned)
# 创建发病率矩阵 -----------------------------------------------------------------
# 2b. 创建 发病率矩阵 (宽格式)
data_mat <- all_data_cleaned %>%
  select(disease_EN, time, mortality_rate) %>%
  distinct(disease_EN, time, .keep_all = TRUE) %>% 
  distinct(disease_EN, time, .keep_all = TRUE) %>% 
  pivot_wider(
    names_from = time, 
    values_from = mortality_rate
  ) %>%
  as.data.frame() %>% 
  tibble::column_to_rownames("disease_EN") %>%
  as.matrix()


# 2c. 创建 疾病分类的 排序因子
disease_EN_classification_df <- all_data_cleaned %>%
  distinct(disease_EN, transmission_group)

disease_EN_factors_raw <- disease_EN_classification_df %>%
  arrange(transmission_group, disease_EN) %>% 
  pull(transmission_group, name = disease_EN) %>% 
  factor(., levels = unique(.))

# 2d. 确保矩阵和因子对齐，并移除“全-NA”的行
data_mat_ordered_raw <- data_mat[names(disease_EN_factors_raw), , drop = FALSE]

# 找到那些所有年份 (所有列) 都是 NA 的行
all_na_rows <- which(rowSums(is.na(data_mat_ordered_raw)) == ncol(data_mat_ordered_raw))

if(length(all_na_rows) > 0) {
  cat(paste("--- 警告: 移除了", length(all_na_rows), "种'全-NA'的疾病: ---\n"))
  cat(paste(rownames(data_mat_ordered_raw)[all_na_rows], collapse = "\n"))
  cat("\n---\n")

  # 从矩阵中移除这些行
  data_mat_ordered <- data_mat_ordered_raw[-all_na_rows, , drop = FALSE]
  
  # 也从因子中移除这些疾病
  disease_EN_factors <- disease_EN_factors_raw[-all_na_rows]
  # 重新应用因子以删除未使用的级别 (drop unused levels)
  disease_EN_factors <- factor(disease_EN_factors, levels = unique(disease_EN_factors))
  
} else {
  cat("--- 检查完毕: 没有'全-NA'的疾病行。---\n")
  data_mat_ordered <- data_mat_ordered_raw
  disease_EN_factors <- disease_EN_factors_raw
}

data_mat_ordered <- data_mat_ordered[, order(as.numeric(colnames(data_mat_ordered)))]


#设置颜色分割点

# 我们想要将数据分为9组
summary(all_data_cleaned$mortality_rate)

num_classes <- 9
data_to_classify <- all_data_cleaned$mortality_rate
jenks_breaks <- classIntervals(data_to_classify, n = num_classes, style = "jenks")
print(jenks_breaks)
# 将计算出的断点提取到一个向量中
jenks_values <- jenks_breaks$brks

print(jenks_values)


# 画图 ----------------------------------------------------------------------
# 1e. 手动设置颜色代表的数值范围 (来自您的代码)
manual_breaks <- c(0, 0.02, 0.10, 0.23, 0.41, 0.69, 0.94, 1.11, 1.41,1.57)
manual_colors <- c("#c4e7ed","#fee5d2","#edd3d2","#fbc3c3",
                   "#f59394","#f27d81","#f15c5c","#ee322e",
                   "#ce1f26","#a41d20")

col_fun_heatmap <- colorRamp2(
  breaks = manual_breaks,
  colors = manual_colors
)

col_fun_heatmap <- colorRamp2(
  breaks = jenks_values, 
  colors = manual_colors
)
# 1f. 设置分类颜色
categories <- unique(disease_EN_factors)

category_colors <- c("#4DAF4A", "#377EB8","#FF7F00",
                     "#E41A1C","#17BECF","#9467bd")

names(category_colors) <- categories




pdf(output_file("figure3b_mortality.pdf"),
    height = 12,
    width=12
)

circos.clear()

# 2a. 设置参数 (使用您的 "开口" 方案)
n_sectors <- length(disease_EN_factors)
n_years <- ncol(data_mat_ordered)
year_labels <- colnames(data_mat_ordered)

gap_degree <- 18 # (开口大小)
gap.degree_vector <- c(rep(0, n_sectors - 1), gap_degree) # (在最后一个扇区后开口)

circos.par(
  start.degree = 90,
  track.margin = c(0,0),
  gap.degree = gap.degree_vector,
  cell.padding = c(0, 0, 0, 0)
)

# 2b. 初始化因子和扇区
init_factor <- factor(
  names(disease_EN_factors), 
  levels = names(disease_EN_factors)
)
circos.initialize(
  factors = init_factor, 
  xlim = c(0, 1)
)

circos.track(
  ylim = c(0, 1), 
  track.height = 0.1,
  bg.border = NA, 
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    circos.text(
      x = 0.5, y = 0.5, 
      labels = disease_name,
      facing = "inside", 
      niceFacing = TRUE,    
      adj = c(0.5, 0.5), 
      cex = 1.2           
    )
  }
)



# 2d. 轨道2：分类环
circos.track(
  ylim = c(0, 1), 
  track.margin = c(0.02, 0),
  track.height = 0.02, 
  bg.border = NA,
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    classification_name <- as.character(disease_EN_factors[disease_name])
    col <- category_colors[classification_name]
    circos.rect(
      xleft = 0, ybottom = 0, xright = 1, ytop = 1,
      col = col, border = NA 
    )
  }
)

# 2e. 轨道3：热图）
circos.track(
  ylim = c(0, n_years), 
  track.height = 0.65,
  bg.border = NA,
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    incidence_vector <- data_mat_ordered[disease_name, ]
    colors <- col_fun_heatmap(incidence_vector)
    
    # 绘制热图矩形
    for(i in 1:n_years) {
      circos.rect(
        xleft = 0, xright = 1, ybottom = i - 1, ytop = i,
        col = colors[i], border =  "black"
      )
    }
    
  }
)




# --- 在最后一个扇区的右侧添加列名 (年份) ---

circos.track(
  # 关键：这不是一个新轨道。
  # 它是 "重新打开" 刚刚绘制的上一个轨道 (即您的 "轨道3：热图")
  track.index = get.current.track.index(), 
  
  # 不绘制此轨道的背景边框
  bg.border = NA, 
  
  # 定义一个函数，该函数将在 *每个扇区* (Sector) 内部运行
  panel.fun = function(x, y){
    
    if(CELL_META$sector.numeric.index == length(levels(init_factor))) { 
      
      # --- 2. 准备坐标 ---
      cn <- colnames(data_mat_ordered) 
      
      n <- length(cn) 
      
      # 计算轨道中 *每个* 单元格 (年份) 的高度。
      # (例如: (16 - 0) / 16 = 1)
      cell_height <- (CELL_META$cell.ylim[2] - CELL_META$cell.ylim[1]) / n 
      
      # 计算 *每个* 单元格 (年份) 的中心 Y 坐标
      # (例如: 0.5, 1.5, 2.5, ... , 15.5)
      y_coords <- seq(CELL_META$cell.ylim[1] + cell_height / 2, 
                      CELL_META$cell.ylim[2] - cell_height / 2, 
                      length.out = n)
      
      # --- 3. 绘制刻度线 (小黑线) ---
      
      # 循环遍历每一年
      for (i in 1:n) { 
        # 绘制一条线
        circos.lines( 
          # X坐标：从扇区的右边缘 (x=1) 开始...
          # ...并向外延伸 1 毫米 (进入 "开口" 区域)
          c(CELL_META$cell.xlim[2], CELL_META$cell.xlim[2] + convert_x(1.5, "mm")), 
          
          # Y坐标：在当前年份单元格的中心 Y 坐标处
          c(y_coords[i], y_coords[i]), 
          
          # 设置线的颜色和宽度
          col = "black", 
          lwd = 0.4
        ) 
      } 
      
      circos.text( 
        # X坐标：在扇区右边缘之外 1.45 毫米处
        # (这比 1 毫米的线稍远，以留出空隙)
        rep(CELL_META$cell.xlim[2], n) + convert_x(1.5, "mm"), 
        
        # Y坐标：每个年份单元格的中心
        y_coords, 
        
        # cex: 字体大小; adj: 对齐方式 (0=左对齐, 0.5=垂直居中)
        cex = 0.9, 
        adj = c(0, 0.5), 
        
        # 要绘制的文本内容 (即 "2004", "2005", ...)
        cn, 
        facing = "inside" 
      ) 
      
      
      circos.text(
        x = CELL_META$cell.xlim[2], y = n_years + 1,
        labels = "Year",
        facing = "inside", cex = 0.9, font = 2, adj = c(0, 0.5)
      )
      
    } 
  })


# 2d. 轨道4：内部分类环
circos.track(
  ylim = c(0, 1), 
  track.height = 0.01, 
  bg.border = NA,
  panel.fun = function(x, y) {
    disease_name <- get.cell.meta.data("sector.index")
    classification_name <- as.character(disease_EN_factors[disease_name])
    col <- category_colors[classification_name]
    circos.rect(
      xleft = 0, ybottom = 0, xright = 1, ytop = 1,
      col = col, border = NA 
    )
  }
)

# (这会在中心 "画中画")
par(new = TRUE)

par(mar = c(0, 0, 0, 0)) 

par(fig = c(0.4, 0.6, 0.4, 0.6), new = TRUE)

# 3. 获取图例的 6 个扇区 (breaks) 和 6 种颜色
legend_factors <- factor(manual_breaks, levels = manual_breaks)

gap_degree <- 30
gap.degree_vector2 <- c(rep(0, length(legend_factors) - 1), gap_degree) # (在最后一个扇区后开口)

# 4. 在这个 *新的小区域* 中绘制一个 *全新的* 6 扇区图
circos.clear() # (这只会清除 *新* 图的参数)
circos.par(
  start.degree = 60, 
  gap.degree = gap.degree_vector2,   
  track.margin = c(0,0),
  cell.padding = c(0, 0, 0, 0)  # <-- 真正的修正
)

circos.initialize(factors = legend_factors, xlim = c(0, 1))


# 5. (图例轨道 1: 绘制色块和标签)
circos.track(
  ylim = c(0, 1), 
  track.height = 0.2, 
  bg.border = NA,
  panel.fun = function(x, y) {
    sector_name <- get.cell.meta.data("sector.index")
    color_index <- which(manual_breaks == sector_name)
    
    # 1. 绘制色块 (不变)
    circos.rect(0, 0, 1, 1, 
                col = manual_colors[color_index], 
                border = NA)
    
    # 默认标签就是 sector_name (比如 "1e-10")
    display_label <- sector_name
    
    # 判断：如果数值等于 1e-10，强制把标签改成 "0" (或者 ">0")
    # 使用 as.numeric 防止字符串格式不同导致的匹配失败
    if(as.numeric(sector_name) == 1e-10) {
      display_label <- "0" 
    }
    
    # 2. 绘制标签 (注意：labels 参数改成用 display_label)
    circos.text(0, y = 0 - convert_y(3, "mm"), 
                labels = display_label,  # <--- 这里用了新变量
                facing = "clockwise", niceFacing = TRUE, cex = 0.8)
    
    
    # 3. 检查这是否是第一个扇区 (添加 "Legend" 标题)
    first_sector_name <- levels(legend_factors)[1]
    
    if(sector_name == first_sector_name) {
      circos.text(
        x = 0, 
        y = 0.5, 
        labels = "Legend",
        facing = "inside", 
        cex = 0.75, 
        font = 2, 
        adj = c(1, 0.5) 
      )
    }
  }
)


grid.text(
  label = "Death rate\n(per 100000)", # 您的新标题
  x = 0.5, 
  y = 0.5,
  gp = gpar(cex = 0.8, fontface = "bold") # (调小一点字体以适应)
)

circos.clear()
dev.off()
