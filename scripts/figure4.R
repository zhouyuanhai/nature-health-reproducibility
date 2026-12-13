library(tidyverse)
library(data.table)
library(patchwork)
library(cowplot)

available_inputs <- c("gbd_figure_source_data.csv", "gbd_china.csv.gz", "gbd_china.csv")
csv_name <- available_inputs[file.exists(file.path(input_root, available_inputs))][1]
if (is.na(csv_name)) stop("Missing Figure 4 source data. See data/README.md.")
china_IBD <- fread(input_file(csv_name))

china_IBD <- china_IBD %>% select(cause_name,
                                  measure_name,location_name,
                                  metric_name,sex_name,
                                  age_name,year,
                                  val,lower,upper) %>% ###提取需要的变量
  rename(measure=measure_name,
         location=location_name,
         metric=metric_name,
         sex=sex_name,
         age=age_name,
         cause=cause_name)

age1 <- c("0-14 years","15-49 years","50-69 years","70+ years")  # 定义75岁及以上的年龄组。共20个年龄段。

# 0-14 years: 代表儿童和青少年时期，是观察疫苗可预防疾病和校园聚集性疫情的关键组。
# 
# 15-49 years: 代表主要的劳动年龄和生育年龄人口，是社会中坚力量，也是性传播疾病等的高发人群。
# 
# 50-69 years: 代表临近退休和退休早期的人群，慢性传染病的影响开始显著。
# 
# 70+ years: 代表高龄老年人群，是传染病导致重症和死亡风险最高的群体。




#筛选出符合要求的疾病数据

infication_GBD <- china_IBD %>% 
  filter(
    cause %in% c("Acute hepatitis A" ,"Acute hepatitis B", "Acute hepatitis C","Acute hepatitis E",
                 "HIV/AIDS","Measles" ,"Rabies","Dengue","Typhoid fever","Paratyphoid fever","Pertussis",
                 "Gonococcal infection","Syphilis","Malaria") &
    metric == "Rate" &
      measure %in% c("Prevalence","DALYs (Disability-Adjusted Life Years)"),
      age %in% age1 &
    year=="2019"&
      sex=="Both"
  )

if (nrow(infication_GBD) != 14L * length(age1) * 2L ||
    anyDuplicated(dplyr::select(infication_GBD, cause, measure, age))) {
  stop("The export must contain one 2019 estimate per cause, measure and age band. See data/README.md.")
}

#创建一个和中国疾病对应的名称


disease_map <- tibble(
  cause=c("Acute hepatitis A" ,"Acute hepatitis B", "Acute hepatitis C","Acute hepatitis E",
          "HIV/AIDS","Measles" ,"Rabies","Dengue","Typhoid fever","Paratyphoid fever","Pertussis",
          "Diphtheria","Gonococcal infection","Syphilis","Malaria"),
  cause2=c(
    "Hepatitis A","Hepatitis B","Hepatitis C","Hepatitis E",
    "AIDS","Measles","Rabies","Dengue Fever","Typhoid Fever","Paratyphoid Fever","Pertussis",
    "Diphtheria","Gonorrhea","Syphilis","Malaria"
  )
)

infication_GBD <- infication_GBD %>% left_join(disease_map,join_by(cause))


data_map <- infication_GBD %>% 
  mutate(
    plot_order=case_when(
      
      age== "0-14 years" & measure=="Prevalence"  ~ "p1",
      age== "15-49 years" & measure=="Prevalence"  ~ "p2",
      age== "50-69 years" & measure=="Prevalence"  ~ "p3",
      age== "70+ years" & measure=="Prevalence"  ~ "p4",
      age== "0-14 years" & measure== "DALYs (Disability-Adjusted Life Years)"  ~ "p5",
      age== "15-49 years" & measure== "DALYs (Disability-Adjusted Life Years)"  ~ "p6",
      age== "50-69 years" & measure== "DALYs (Disability-Adjusted Life Years)"  ~ "p7",
      age== "70+ years" & measure== "DALYs (Disability-Adjusted Life Years)"  ~ "p8",
      
    )
  )

unique(data_map$plot_order)


#设置颜色
my_colors <- c(
  "AIDS" = "#0c77b8",
  "Gonorrhea" ="#1ab7c1",
  "Hepatitis B"="#c775ab",
  "Hepatitis A"="#36a048",
  "Syphilis"="#f58030",
  "Hepatitis C"="#690997",
  "Hepatitis E"="#8e5153",
  "Measles"="#86a2ca",
  "Rabies" = "#97243d",
  "Dengue Fever" ="#aab33e" ,
  "Typhoid Fever"="#6a6698",
  "Paratyphoid Fever"="#f9c3bf",
  "Pertussis"="#e92a2a" ,
  "Malaria" ="#0aa17e"
 
 )

stat_data <- data_map %>% arrange(age, measure,desc( val)) %>% 
  select(cause, measure,age,val,lower ,upper ) %>%  
  mutate(across(where(is.numeric), ~round(., 2)))


# 开始画图 --------------------------------------------------------------------

plot_list <- list()
plot_ids <- paste0("p", 1:8)

for (id in plot_ids) {
  current_data <- data_map %>% filter(plot_order == id)
  
  current_data <- current_data %>% 
    mutate(cause2=fct_reorder(cause2,val,.fun = max,.desc = TRUE))
  
  p <- ggplot()+
    geom_col(data = current_data,#明确数据来源
             aes(x = cause2, y=val,fill = cause2)) +#设置映射
    
    coord_polar(theta = "x", start = 0) +
    scale_y_continuous(labels = scales::label_comma()) +
    scale_fill_manual(values = my_colors) + 
    theme_minimal() +
    theme(
      axis.text.x = element_blank(),  # 完全隐藏x轴文本
      axis.ticks.x = element_blank(),  # 隐藏x轴刻度线
      axis.title.x = element_blank(),  # 确保x轴标题隐
      axis.title.y = element_blank(),
      axis.text.y = element_text(size = 8, color = "black"),  # 显示y轴刻度值
      axis.ticks.y = element_line(color ="#7F7F7F"),         # 显示y轴刻度线
      # axis.line.y = element_line(color ="#7F7F7F"),          # 显示y轴线
      
      panel.grid.major.y = element_line(color = "grey80", linewidth = 0.65),
     
      panel.grid.major.x = element_line(color = "grey80", linewidth = 0.65),
      legend.position = "bottom",               # 图例放在底部
      legend.title = element_blank(),
      legend.direction = "horizontal", 
      legend.box.spacing = unit(0.2, "cm"),     # 调整图例与图的间距
      legend.key.size = unit(0.4, "cm"), 
      legend.spacing.x = unit(0.1, "cm"),
      legend.text = element_text(size = 8)      # 图例文字大小
    )+
    guides(fill = guide_legend(nrow = 3))       # 强制单行显示
  
  plot_list[[id]] <- p
}

# 2a. 定义列标题文本
col_title_texts <- c(
  "0-14 years old", "15-49 years old", "50-69 years old", "70+ years old"
)

row_title_texts <- c(
  "Rate for prevalence(per 100,000)","Rate for DALYs(per 100,000)"
)

# 创建列标题图 (4个)
col_title_plots <- list()
for (i in 1:4) {
  col_title_plots[[i]] <- ggplot() +
    annotate(
      "text",
      x = 0.5, y = 0.5, # 放在中心
      label = col_title_texts[i],
      hjust = 0.5, vjust = 0.5, # 居中对齐
      color = "#0C0B0B",     # 文字颜色
      size = 6,              # 字体大小
      fontface = "bold"
    ) +
    theme_void() 
}


row_title_plots <- list()
for (i in 1:2) {
  row_title_plots[[i]] <- ggplot() +
    annotate(
      "text",
      x = 0.5, y = 0.5,
      label = row_title_texts[i],
      hjust = 0.5, vjust = 0.5,
      color = "#0C0B0B",
      size = 6,
      fontface = "bold",
      angle = 90
    ) +
    theme_void()  # 严格限制范围，不扩展
}

# --- 步骤 3: 使用 patchwork 组合所有图表和标题图 ---

plots_matrix <- wrap_plots(plot_list, ncol = 4, byrow = TRUE) 


# 3d. 最终组合 (一个空单元格 + 列标题行) / (行标题列 + 裸图矩阵)
# 这里需要一个空的占位符在左上角
empty_plot <- ggplot() + theme_void()


design <- "DB
           CA"

final_plot_layout <- wrap_plots(
  D = empty_plot,
  B = wrap_plots(col_title_plots, nrow = 1),
  C = wrap_plots(row_title_plots, ncol = 1) + 
    plot_layout(heights = c(1, 1)),  # 确保行标题均匀分布
  A = plots_matrix,
  design = design,
  widths = c(0.1, 1),
  heights = c(0.3, 2)
)



print(final_plot_layout)



ggsave(output_file("figure4_gbd_age.pdf"),
       plot = final_plot_layout,
       width = 52,
       height =30,
       units = "cm",
       dpi = 300)







####折线图

infication_data <- china_IBD %>% 
  filter(
    cause %in% c("Acute hepatitis A" ,"Acute hepatitis B", "Acute hepatitis C","Acute hepatitis E",
                 "HIV/AIDS","Measles" ,"Rabies","Dengue","Typhoid fever","Paratyphoid fever","Pertussis",
                 "Gonococcal infection","Syphilis","Malaria") ,
    sex != "Both" ,
    year %in% c(2005:2019) ,
    measure %in% c("Prevalence","DALYs (Disability-Adjusted Life Years)") ,
    (metric == "Number" & age =="All ages") | (metric == "Rate" & age =="Age-standardized"))



infication_data <- infication_data %>% left_join(disease_map,join_by(cause))

colnames(infication_data)

plot_data <- infication_data %>% 
  mutate(
    plot_order=case_when(
      #乙肝
      cause2 == "Hepatitis B" & measure=="Prevalence" ~ "p1",
      cause2 == "Hepatitis C" & measure=="Prevalence" ~ "p2",
      cause2 == "AIDS" & measure=="Prevalence" ~ "p3",
      cause2 == "Gonorrhea" & measure=="Prevalence" ~ "p4",
      cause2 == "Syphilis" & measure=="Prevalence" ~ "p5",
      cause2 == "Pertussis" & measure=="Prevalence" ~ "p6",
      cause2 == "Measles" & measure=="Prevalence" ~ "p7",
      
      
      cause2 == "Hepatitis B" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p8",
      cause2 == "Hepatitis C" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p9",
      cause2 == "AIDS" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p10",
      cause2 == "Gonorrhea" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p11",
      cause2 == "Syphilis" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p12",
      cause2 == "Pertussis" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p13",
      cause2 == "Measles" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p14",
     
      
       #登革热
      cause2 == "Dengue Fever" & measure=="Prevalence" ~ "p15",
      cause2 == "Malaria" & measure=="Prevalence" ~ "p16",
      cause2 == "Hepatitis A"  & measure=="Prevalence" ~ "p17",
      cause2 == "Hepatitis E" & measure=="Prevalence" ~ "p18",
      cause2 == "Typhoid Fever" & measure=="Prevalence" ~ "p19",
      cause2 == "Paratyphoid Fever" & measure=="Prevalence" ~ "p20",
      cause2 == "Rabies" & measure=="Prevalence" ~ "p21",
      
      
      
      cause2 == "Dengue Fever" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p22",
      cause2 == "Malaria" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p23",
      cause2 == "Hepatitis A"  & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p24",
      cause2 == "Hepatitis E" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p25",
      cause2 == "Typhoid Fever" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p26",
      cause2 == "Paratyphoid Fever" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p27",
      cause2 == "Rabies" & measure=="DALYs (Disability-Adjusted Life Years)" ~ "p28"
      
    )
  ) %>% filter(!is.na(plot_order))


# --- 步骤 1: 创建20张【完全没有标题】的图 ---
plot_list <- list()
plot_ids <- paste0("p", 1:length(unique(plot_data$plot_order)))

for (id in plot_ids) {
  current_data <- plot_data %>% filter(plot_order == id)
  
  cause2 <- unique(current_data$cause2)[1]
  
  #设置本次画图数据
  data_rate=subset(current_data,metric=="Rate")
  data_number=subset(current_data,metric=="Number")
  
  ad_factor_original <- max(data_rate$val, na.rm = TRUE) / max(data_number$val, na.rm = TRUE)
  ad_factor <- ad_factor_original*0.42
  
  #画图
  p <- ggplot() + 
    
    geom_col(data = data_number, 
             aes(x = year, y = val, fill = sex),
             position = position_dodge(width = 0.8), width = 0.8) +
    
    geom_errorbar(data = data_number, 
                  aes(x = year, ymin = lower, ymax = upper, group = sex),
                  position = position_dodge(width = 0.8), width = 0.25, color = "black") +
    
    geom_line(data = data_rate, 
              aes(x = year, y = val / ad_factor, color = sex, group = sex), 
              size = 1) +
    
    geom_ribbon(data = data_rate, 
                aes(x = year, ymin = lower / ad_factor, ymax = upper / ad_factor, fill = sex), 
                alpha = 0.2) +
    
    # --- 主要修改在这里 ---
    # 将两个 scale_*_manual 的 name 设置为完全相同的值，例如 "Sex"
    scale_fill_manual(
      name = "Gender, Number", 
      values = c("Male" = "#4474b3", "Female" = "#fc8d58")
    ) +
    scale_color_manual(
      name = "Gender, Age-standardized Rate (per 100,000)", 
      values = c("Male" = "#4474b3", "Female" = "#fc8d58") # (可选)让线条颜色更深以突出
    ) +
    
    
    scale_y_continuous(
      labels = scales::label_comma(),
      sec.axis = sec_axis(~ . * ad_factor, name = "") # 建议保留Y轴标题
    ) +
    
    labs(title = cause2,x = "") + 
    
    theme_bw() + 
    theme(
      
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(size = 12),
      axis.text.y = element_text(size = 12)
    )
  
  
  if (id %in% c("p1","p15")) {
      p <- p +
        labs(y="Prevalence")+
      theme(
        axis.title.y = element_text(hjust = 0.5, size = 16, face = "bold") # 标题居中、加粗、调字号
      )
  }
  
  if (id %in% c("p8","p22")) {
    p <- p +
      labs(y="DALYs")+
      theme(
        axis.title.y = element_text(hjust = 0.5, size = 16, face = "bold") # 标题居中、加粗、调字号
      )
  }
  
  if (!id %in% c("p1","p8","p15","p22") ) {
    # 如果不在第一列，就用 theme() 移除y轴相关元素
    p <- p + theme(
      axis.title.y = element_blank()
    )
  }
  
  plot_list[[id]] <- p
}


plots_matrix <- wrap_plots(plot_list, ncol = 7, byrow = TRUE)




#创建y轴标题
y_axis_title_number <- ggplot() + 
  annotate("text", x = 0.5, y = 0.5, 
           label = "Number",
           color = "#0C0B0B",     # (可选) 不同的文字颜色
           size = 8,
           fontface = "bold",
           angle = 90) +
  theme_void()

y_axis_title_Rate <- ggplot() + 
  annotate("text", x = 0.5, y = 0.5, 
           label = "Gender, Age-standardized Rate (per 100,000)", 
           color = "#0C0B0B",     # (可选) 不同的文字颜色
           size = 8,
           fontface = "bold",
           angle=270) +
  theme_void()



final_plot_layout <- y_axis_title_number |  
  (plots_matrix & theme(plot.margin = margin(t = 5.5, r = -5, b = 5.5, l = 1, unit = "pt"))) | 
   y_axis_title_Rate

# 使用 plot_layout() 来设置每个组件的相对宽度
# 这里我们有4个组件，所以需要一个包含4个数字的向量
final_plot_layout <- final_plot_layout + 
  plot_layout(
    widths = c(0.2,8,0.2, 0.2) ,
    guides = 'collect'
  ) &
  
  theme(legend.position = 'bottom')

#给拼接好的图形添加标题

final_plot_styled <- final_plot_layout +
  plot_annotation(
    title = "",
    theme = theme(
      # plot.title 对应 title 参数的样式
      plot.title = element_text(
        hjust = 0.5,    # 水平居中
        size = 22,      # 字体大小
        face = "bold"   # 字体加粗
      )
    ))


# 打印最终图形
print(final_plot_styled)



ggsave(output_file("gbd_sex_trends.pdf"),
       plot = final_plot_styled,
       width = 30, 
       height = 14,  
       units = "in")
