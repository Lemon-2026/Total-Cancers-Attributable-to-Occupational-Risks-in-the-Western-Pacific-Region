setwd("E:/OC/Results")

library(easyGBDR)
GBD_edition(2023)
library(ggplot2)
library(dplyr)
library(data.table)

########读取数据########
df <- GBDread(folder=T,foldername ="E:/OC/Data" )

colnames(df)
unique_variable <- list(measure=unique(df$measure),
                        location=unique(df$location),
                        sex=unique(df$sex),
                        age=unique(df$age),
                        cause=unique(df$cause),
                        rei=unique(df$rei),
                        metric=unique(df$metric),
                        year=unique(df$year))
unique_variable


########GBD地图########

# 加载地图和数据处理包
library(maps)
library(mapdata)
library(ggplot2)
library(dplyr)
library(ggsci)

# 1. 准备数据
D1_ASR_1990 <- df |>
  filter(metric == "Rate") |>
  filter(cause == "Total cancers") |>
  filter(age == "Age-standardized") |>
  filter(sex == "Both") |>
  filter(year == 1990) |>
  filter(measure == "Deaths") |>
  filter(location %in% c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region")) |>
  distinct(location, .keep_all = TRUE)

# 输出数据检查
cat("原始数据中国家数量:", nrow(D1_ASR_1990), "\n")
cat("国家列表:\n")
print(D1_ASR_1990$location)

# 2. 创建七分位数分组
n_groups <- 7

# 计算七分位点
breaks <- quantile(D1_ASR_1990$val, 
                   probs = seq(0, 1, length.out = n_groups + 1),
                   na.rm = TRUE)

# 创建分位数标签，显示具体数值范围
quantile_labels <- c()
for(i in 1:n_groups) {
  quantile_labels[i] <- sprintf("Q%d: %.3f-%.3f", 
                                i, breaks[i], breaks[i+1])
}

# 输出七分位数值范围
cat("=== 七分位数值范围 ===\n")
for(i in 1:n_groups) {
  cat(quantile_labels[i], "\n")
}

# 创建分组变量
D1_ASR_1990$val2 <- cut(D1_ASR_1990$val,
                        breaks = breaks,
                        labels = quantile_labels,
                        include.lowest = TRUE)

# 3. 扩展国家名称映射表
D1_ASR_1990 <- D1_ASR_1990 |>
  mutate(
    map_region = case_when(
      location == "Lao People's Democratic Republic" ~ "Laos",
      location == "Viet Nam" ~ "Vietnam",
      location == "Republic of Korea" ~ "South Korea",
      location == "Micronesia (Federated States of)" ~ "Micronesia",
      location == "Brunei Darussalam" ~ "Brunei",
      location == "Cook Islands" ~ "Cook Islands",
      location == "Northern Mariana Islands" ~ "Northern Mariana Islands",
      location == "American Samoa" ~ "American Samoa",
      location == "Guam" ~ "Guam",
      location == "Tokelau" ~ "Tokelau",
      location == "Niue" ~ "Niue",
      location == "Marshall Islands" ~ "Marshall Islands",
      location == "Palau" ~ "Palau",
      location == "Tuvalu" ~ "Tuvalu",
      location == "Kiribati" ~ "Kiribati",
      location == "Solomon Islands" ~ "Solomon Islands",
      location == "Vanuatu" ~ "Vanuatu",
      location == "Fiji" ~ "Fiji",
      location == "Samoa" ~ "Samoa",
      location == "Tonga" ~ "Tonga",
      location == "Nauru" ~ "Nauru",
      location == "Papua New Guinea" ~ "Papua New Guinea",
      location == "Australia" ~ "Australia",
      location == "New Zealand" ~ "New Zealand",
      location == "Japan" ~ "Japan",
      location == "China" ~ "China",
      location == "Mongolia" ~ "Mongolia",
      location == "Taiwan (Province of China)" ~ "Taiwan",
      location == "Philippines" ~ "Philippines",
      location == "Indonesia" ~ "Indonesia",
      location == "Malaysia" ~ "Malaysia",
      location == "Singapore" ~ "Singapore",
      location == "Cambodia" ~ "Cambodia",
      location == "Thailand" ~ "Thailand",
      location == "Myanmar" ~ "Myanmar",
      TRUE ~ location
    )
  )

cat("\n映射后的国家名称:\n")
print(unique(D1_ASR_1990$map_region))

# 4. 获取世界地图数据
world_map <- map_data("world")

# 定义西太平洋地区所有国家（使用mapdata包中的标准名称）
wp_countries <- c(
  "American Samoa", "Australia", "Brunei", "Cambodia", "China", 
  "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", 
  "Laos", "Malaysia", "Marshall Islands", "Micronesia", "Mongolia", 
  "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", 
  "Papua New Guinea", "Philippines", "South Korea", "Samoa", "Singapore", 
  "Solomon Islands", "Taiwan", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", 
  "Vietnam", "Thailand", "Myanmar", "Bangladesh", "India", "Sri Lanka",
  "North Korea", "Timor-Leste", "New Caledonia", "French Polynesia"
)

# 筛选西太平洋地区
wp_map_data <- world_map %>%
  filter(region %in% wp_countries)

cat("\n地图数据中的国家数量:", length(unique(wp_map_data$region)), "\n")
cat("地图中国家列表:\n")
print(sort(unique(wp_map_data$region)))

# 5. 合并数据
map_plot_data <- wp_map_data |>
  left_join(D1_ASR_1990, by = c("region" = "map_region"))

# 检查合并结果
cat("\n合并后有数据的国家数量:", length(unique(map_plot_data$region[!is.na(map_plot_data$val2)])), "\n")
cat("成功匹配的国家:\n")
print(unique(map_plot_data$region[!is.na(map_plot_data$val2)]))

# 6. 定义标准 Lancet 配色（已调换Q6和Q2的颜色）
lancet_palette <- c(
  "#7b95c6",  # 深蓝色
  "#49c2d9",  # 绿色
  "#67a583",  # 青色
  "#d0e2c0",  # 紫色
  "#fded95",  # 橙色
  "#f59c7c",  # 红色
  "#c85e62"   # 深红色
)

# 确保颜色与七分组匹配
if (n_groups <= length(lancet_palette)) {
  lancet_colors <- lancet_palette[1:n_groups]
} else {
  # 如果需要更多颜色，使用颜色插值
  lancet_colors <- colorRampPalette(lancet_palette)(n_groups)
}

# 7. 绘制西太平洋地区地图
wp_map_septile <- ggplot() +
  # 绘制基础地图（所有西太平洋国家轮廓）
  geom_polygon(data = wp_map_data,
               aes(x = long, y = lat, group = group),
               fill = "grey95", color = "grey80", linewidth = 0.2) +
  
  # 绘制有数据的国家（着色）
  geom_polygon(data = map_plot_data[!is.na(map_plot_data$val2), ],
               aes(x = long, y = lat, group = group, fill = val2),
               color = "black", linewidth = 0.3) +
  
  # 关键修改1：使用coord_fixed保持正确的地图比例
  coord_fixed(
    xlim = c(65, 185),
    ylim = c(-50, 60),
    ratio = 1.1  # 调整纵横比，使地图更自然
  ) +
  
  # 关键修改2：使用完整的经度范围
  scale_x_continuous(
    name = "Longitude (°E)",
    breaks = seq(60, 180, by = 30),
    labels = c("60°E", "90°E", "120°E", "150°E", "180°"),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    name = "Latitude",
    breaks = seq(-50, 60, by = 10),
    labels = function(x) {
      dir <- ifelse(x < 0, "S", ifelse(x > 0, "N", ""))
      paste0(abs(x), "°", dir)
    },
    expand = c(0, 0)
  ) +
  
  # 使用标准 Lancet 配色
  scale_fill_manual(
    name = "ASR Septile with Value Range",
    values = setNames(lancet_colors, quantile_labels),
    na.value = "grey95",
    drop = FALSE,
    breaks = quantile_labels,
    guide = guide_legend(
      title.position = "top",
      title.hjust = 0.5,
      ncol = 1,
      keywidth = unit(0.8, "cm"),
      keyheight = unit(0.4, "cm")
    )
  ) +
  
  # 修改主题
  theme_bw() +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = 16, 
      face = "bold", 
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      hjust = 0.5, 
      size = 12, 
      margin = margin(b = 10)
    ),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 8),
    legend.background = element_rect(fill = "transparent"),
    legend.box.background = element_rect(fill = "transparent", color = NA),
    
    # 移除经纬度网格线
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # 设置背景透明
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA),
    
    # 调整坐标轴
    axis.text = element_text(size = 9, color = "black"),
    axis.title = element_text(size = 10, face = "bold"),
    
    # 面板边框
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  ) +
  
  # 添加标题
  labs(
    title = "Occupational Cancer Deaths in Western Pacific Region (1990)",
    subtitle = "Age-standardized Death Rates per 100,000 population (Septiles)",
    x = "Longitude",
    y = "Latitude"
  )

# 8. 显示地图
print(wp_map_septile)

# 9. 保存地图
ggsave("OC_Map_ASR_1990_Deaths.pdf", 
       wp_map_septile, 
       width = 10,    # 增加宽度以适应西太平洋地区
       height = 8,    # 增加高度以保持比例
       dpi = 600,
       bg = "transparent")


########GBD地图########

# 加载地图和数据处理包
library(maps)
library(mapdata)
library(ggplot2)
library(dplyr)
library(ggsci)

# 1. 准备数据
D1_ASR_2023 <- df |>
  filter(metric == "Rate") |>
  filter(cause == "Total cancers") |>
  filter(age == "Age-standardized") |>
  filter(sex == "Both") |>
  filter(year == 2023) |>
  filter(measure == "Deaths") |>
  filter(location %in% c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region")) |>
  distinct(location, .keep_all = TRUE)

# 输出数据检查
cat("原始数据中国家数量:", nrow(D1_ASR_2023), "\n")
cat("国家列表:\n")
print(D1_ASR_2023$location)

# 2. 创建七分位数分组
n_groups <- 7

# 计算七分位点
breaks <- quantile(D1_ASR_2023$val, 
                   probs = seq(0, 1, length.out = n_groups + 1),
                   na.rm = TRUE)

# 创建分位数标签，显示具体数值范围
quantile_labels <- c()
for(i in 1:n_groups) {
  quantile_labels[i] <- sprintf("Q%d: %.3f-%.3f", 
                                i, breaks[i], breaks[i+1])
}

# 输出七分位数值范围
cat("=== 七分位数值范围 ===\n")
for(i in 1:n_groups) {
  cat(quantile_labels[i], "\n")
}

# 创建分组变量
D1_ASR_2023$val2 <- cut(D1_ASR_2023$val,
                        breaks = breaks,
                        labels = quantile_labels,
                        include.lowest = TRUE)

# 3. 扩展国家名称映射表
D1_ASR_2023 <- D1_ASR_2023 |>
  mutate(
    map_region = case_when(
      location == "Lao People's Democratic Republic" ~ "Laos",
      location == "Viet Nam" ~ "Vietnam",
      location == "Republic of Korea" ~ "South Korea",
      location == "Micronesia (Federated States of)" ~ "Micronesia",
      location == "Brunei Darussalam" ~ "Brunei",
      location == "Cook Islands" ~ "Cook Islands",
      location == "Northern Mariana Islands" ~ "Northern Mariana Islands",
      location == "American Samoa" ~ "American Samoa",
      location == "Guam" ~ "Guam",
      location == "Tokelau" ~ "Tokelau",
      location == "Niue" ~ "Niue",
      location == "Marshall Islands" ~ "Marshall Islands",
      location == "Palau" ~ "Palau",
      location == "Tuvalu" ~ "Tuvalu",
      location == "Kiribati" ~ "Kiribati",
      location == "Solomon Islands" ~ "Solomon Islands",
      location == "Vanuatu" ~ "Vanuatu",
      location == "Fiji" ~ "Fiji",
      location == "Samoa" ~ "Samoa",
      location == "Tonga" ~ "Tonga",
      location == "Nauru" ~ "Nauru",
      location == "Papua New Guinea" ~ "Papua New Guinea",
      location == "Australia" ~ "Australia",
      location == "New Zealand" ~ "New Zealand",
      location == "Japan" ~ "Japan",
      location == "China" ~ "China",
      location == "Mongolia" ~ "Mongolia",
      location == "Taiwan (Province of China)" ~ "Taiwan",
      location == "Philippines" ~ "Philippines",
      location == "Indonesia" ~ "Indonesia",
      location == "Malaysia" ~ "Malaysia",
      location == "Singapore" ~ "Singapore",
      location == "Cambodia" ~ "Cambodia",
      location == "Thailand" ~ "Thailand",
      location == "Myanmar" ~ "Myanmar",
      TRUE ~ location
    )
  )

cat("\n映射后的国家名称:\n")
print(unique(D1_ASR_2023$map_region))

# 4. 获取世界地图数据
world_map <- map_data("world")

# 定义西太平洋地区所有国家（使用mapdata包中的标准名称）
wp_countries <- c(
  "American Samoa", "Australia", "Brunei", "Cambodia", "China", 
  "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", 
  "Laos", "Malaysia", "Marshall Islands", "Micronesia", "Mongolia", 
  "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", 
  "Papua New Guinea", "Philippines", "South Korea", "Samoa", "Singapore", 
  "Solomon Islands", "Taiwan", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", 
  "Vietnam", "Thailand", "Myanmar", "Bangladesh", "India", "Sri Lanka",
  "North Korea", "Timor-Leste", "New Caledonia", "French Polynesia"
)

# 筛选西太平洋地区
wp_map_data <- world_map %>%
  filter(region %in% wp_countries)

cat("\n地图数据中的国家数量:", length(unique(wp_map_data$region)), "\n")
cat("地图中国家列表:\n")
print(sort(unique(wp_map_data$region)))

# 5. 合并数据
map_plot_data <- wp_map_data |>
  left_join(D1_ASR_2023, by = c("region" = "map_region"))

# 检查合并结果
cat("\n合并后有数据的国家数量:", length(unique(map_plot_data$region[!is.na(map_plot_data$val2)])), "\n")
cat("成功匹配的国家:\n")
print(unique(map_plot_data$region[!is.na(map_plot_data$val2)]))

# 6. 定义标准 Lancet 配色（已调换Q6和Q2的颜色）
lancet_palette <- c(
  "#7b95c6",  # 深蓝色
  "#49c2d9",  # 绿色
  "#67a583",  # 青色
  "#d0e2c0",  # 紫色
  "#fded95",  # 橙色
  "#f59c7c",  # 红色
  "#c85e62"   # 深红色
)

# 确保颜色与七分组匹配
if (n_groups <= length(lancet_palette)) {
  lancet_colors <- lancet_palette[1:n_groups]
} else {
  # 如果需要更多颜色，使用颜色插值
  lancet_colors <- colorRampPalette(lancet_palette)(n_groups)
}

# 7. 绘制西太平洋地区地图
wp_map_septile <- ggplot() +
  # 绘制基础地图（所有西太平洋国家轮廓）
  geom_polygon(data = wp_map_data,
               aes(x = long, y = lat, group = group),
               fill = "grey95", color = "grey80", linewidth = 0.2) +
  
  # 绘制有数据的国家（着色）
  geom_polygon(data = map_plot_data[!is.na(map_plot_data$val2), ],
               aes(x = long, y = lat, group = group, fill = val2),
               color = "black", linewidth = 0.3) +
  
  # 关键修改1：使用coord_fixed保持正确的地图比例
  coord_fixed(
    xlim = c(65, 185),
    ylim = c(-50, 60),
    ratio = 1.1  # 调整纵横比，使地图更自然
  ) +
  
  # 关键修改2：使用完整的经度范围
  scale_x_continuous(
    name = "Longitude (°E)",
    breaks = seq(60, 180, by = 30),
    labels = c("60°E", "90°E", "120°E", "150°E", "180°"),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    name = "Latitude",
    breaks = seq(-50, 60, by = 10),
    labels = function(x) {
      dir <- ifelse(x < 0, "S", ifelse(x > 0, "N", ""))
      paste0(abs(x), "°", dir)
    },
    expand = c(0, 0)
  ) +
  
  # 使用标准 Lancet 配色
  scale_fill_manual(
    name = "ASR Septile with Value Range",
    values = setNames(lancet_colors, quantile_labels),
    na.value = "grey95",
    drop = FALSE,
    breaks = quantile_labels,
    guide = guide_legend(
      title.position = "top",
      title.hjust = 0.5,
      ncol = 1,
      keywidth = unit(0.8, "cm"),
      keyheight = unit(0.4, "cm")
    )
  ) +
  
  # 修改主题
  theme_bw() +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = 16, 
      face = "bold", 
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      hjust = 0.5, 
      size = 12, 
      margin = margin(b = 10)
    ),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 8),
    legend.background = element_rect(fill = "transparent"),
    legend.box.background = element_rect(fill = "transparent", color = NA),
    
    # 移除经纬度网格线
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # 设置背景透明
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA),
    
    # 调整坐标轴
    axis.text = element_text(size = 9, color = "black"),
    axis.title = element_text(size = 10, face = "bold"),
    
    # 面板边框
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  ) +
  
  # 添加标题
  labs(
    title = "Occupational Cancer Deaths in Western Pacific Region (2023)",
    subtitle = "Age-standardized Death Rates per 100,000 population (Septiles)",
    x = "Longitude",
    y = "Latitude"
  )

# 8. 显示地图
print(wp_map_septile)

# 9. 保存地图
ggsave("OC_Map_ASR_2023_Deaths.pdf", 
       wp_map_septile, 
       width = 10,    # 增加宽度以适应西太平洋地区
       height = 8,    # 增加高度以保持比例
       dpi = 600,
       bg = "transparent")






















# 1. 准备数据
case_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="2023")  |> 
  filter(measure=="Deaths") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(case_2023)

case_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="1990")  |> 
  filter(measure=="Deaths") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(case_1990)

case_1990 <- case_1990[,c(2,9)]
case_2023 <- case_2023[,c(2,9)]

names(case_1990) <- c('location','case_1990')
names(case_2023) <- c('location','case_2023')

D1_CAN_1990_2023 <- merge(case_1990, case_2023, by='location')

D1_CAN_1990_2023$val <- (D1_CAN_1990_2023$case_2023-D1_CAN_1990_2023$case_1990)/D1_CAN_1990_2023$case_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û

D1_CAN_1990_2023 <- distinct(D1_CAN_1990_2023, location, .keep_all = TRUE)
print(D1_CAN_1990_2023)

# 输出数据检查
cat("原始数据中国家数量:", nrow(D1_CAN_1990_2023), "\n")
cat("国家列表:\n")
print(D1_CAN_1990_2023$location)

# 2. 创建七分位数分组
n_groups <- 7

# 计算七分位点
breaks <- quantile(D1_CAN_1990_2023$val, 
                   probs = seq(0, 1, length.out = n_groups + 1),
                   na.rm = TRUE)

# 创建分位数标签，显示具体数值范围
quantile_labels <- c()
for(i in 1:n_groups) {
  quantile_labels[i] <- sprintf("Q%d: %.3f-%.3f", 
                                i, breaks[i], breaks[i+1])
}

# 输出七分位数值范围
cat("=== 七分位数值范围 ===\n")
for(i in 1:n_groups) {
  cat(quantile_labels[i], "\n")
}

# 创建分组变量
D1_CAN_1990_2023$val2 <- cut(D1_CAN_1990_2023$val,
                             breaks = breaks,
                             labels = quantile_labels,
                             include.lowest = TRUE)

# 3. 扩展国家名称映射表
D1_CAN_1990_2023 <- D1_CAN_1990_2023 |>
  mutate(
    map_region = case_when(
      location == "Lao People's Democratic Republic" ~ "Laos",
      location == "Viet Nam" ~ "Vietnam",
      location == "Republic of Korea" ~ "South Korea",
      location == "Micronesia (Federated States of)" ~ "Micronesia",
      location == "Brunei Darussalam" ~ "Brunei",
      location == "Cook Islands" ~ "Cook Islands",
      location == "Northern Mariana Islands" ~ "Northern Mariana Islands",
      location == "American Samoa" ~ "American Samoa",
      location == "Guam" ~ "Guam",
      location == "Tokelau" ~ "Tokelau",
      location == "Niue" ~ "Niue",
      location == "Marshall Islands" ~ "Marshall Islands",
      location == "Palau" ~ "Palau",
      location == "Tuvalu" ~ "Tuvalu",
      location == "Kiribati" ~ "Kiribati",
      location == "Solomon Islands" ~ "Solomon Islands",
      location == "Vanuatu" ~ "Vanuatu",
      location == "Fiji" ~ "Fiji",
      location == "Samoa" ~ "Samoa",
      location == "Tonga" ~ "Tonga",
      location == "Nauru" ~ "Nauru",
      location == "Papua New Guinea" ~ "Papua New Guinea",
      location == "Australia" ~ "Australia",
      location == "New Zealand" ~ "New Zealand",
      location == "Japan" ~ "Japan",
      location == "China" ~ "China",
      location == "Mongolia" ~ "Mongolia",
      location == "Taiwan (Province of China)" ~ "Taiwan",
      location == "Philippines" ~ "Philippines",
      location == "Indonesia" ~ "Indonesia",
      location == "Malaysia" ~ "Malaysia",
      location == "Singapore" ~ "Singapore",
      location == "Cambodia" ~ "Cambodia",
      location == "Thailand" ~ "Thailand",
      location == "Myanmar" ~ "Myanmar",
      TRUE ~ location
    )
  )

cat("\n映射后的国家名称:\n")
print(unique(D1_CAN_1990_2023$map_region))

# 4. 获取世界地图数据
world_map <- map_data("world")

# 定义西太平洋地区所有国家（使用mapdata包中的标准名称）
wp_countries <- c(
  "American Samoa", "Australia", "Brunei", "Cambodia", "China", 
  "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", 
  "Laos", "Malaysia", "Marshall Islands", "Micronesia", "Mongolia", 
  "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", 
  "Papua New Guinea", "Philippines", "South Korea", "Samoa", "Singapore", 
  "Solomon Islands", "Taiwan", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", 
  "Vietnam", "Thailand", "Myanmar", "Bangladesh", "India", "Sri Lanka",
  "North Korea", "Timor-Leste", "New Caledonia", "French Polynesia"
)

# 筛选西太平洋地区
wp_map_data <- world_map %>%
  filter(region %in% wp_countries)

cat("\n地图数据中的国家数量:", length(unique(wp_map_data$region)), "\n")
cat("地图中国家列表:\n")
print(sort(unique(wp_map_data$region)))

# 5. 合并数据
map_plot_data <- wp_map_data |>
  left_join(D1_CAN_1990_2023, by = c("region" = "map_region"))

# 检查合并结果
cat("\n合并后有数据的国家数量:", length(unique(map_plot_data$region[!is.na(map_plot_data$val2)])), "\n")
cat("成功匹配的国家:\n")
print(unique(map_plot_data$region[!is.na(map_plot_data$val2)]))

# 6. 定义标准 Lancet 配色（已调换Q6和Q2的颜色）
lancet_palette <- c(
  "#7b95c6",  # 深蓝色
  "#49c2d9",  # 绿色
  "#67a583",  # 青色
  "#d0e2c0",  # 紫色
  "#fded95",  # 橙色
  "#f59c7c",  # 红色
  "#c85e62"   # 深红色
)

# 确保颜色与七分组匹配
if (n_groups <= length(lancet_palette)) {
  lancet_colors <- lancet_palette[1:n_groups]
} else {
  # 如果需要更多颜色，使用颜色插值
  lancet_colors <- colorRampPalette(lancet_palette)(n_groups)
}

# 7. 绘制西太平洋地区地图
wp_map_septile <- ggplot() +
  # 绘制基础地图（所有西太平洋国家轮廓）
  geom_polygon(data = wp_map_data,
               aes(x = long, y = lat, group = group),
               fill = "grey95", color = "grey80", linewidth = 0.2) +
  
  # 绘制有数据的国家（着色）
  geom_polygon(data = map_plot_data[!is.na(map_plot_data$val2), ],
               aes(x = long, y = lat, group = group, fill = val2),
               color = "black", linewidth = 0.3) +
  
  # 关键修改1：使用coord_fixed保持正确的地图比例
  coord_fixed(
    xlim = c(65, 185),
    ylim = c(-50, 60),
    ratio = 1.1  # 调整纵横比，使地图更自然
  ) +
  
  # 关键修改2：使用完整的经度范围
  scale_x_continuous(
    name = "Longitude (°E)",
    breaks = seq(60, 180, by = 30),
    labels = c("60°E", "90°E", "120°E", "150°E", "180°"),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    name = "Latitude",
    breaks = seq(-50, 60, by = 10),
    labels = function(x) {
      dir <- ifelse(x < 0, "S", ifelse(x > 0, "N", ""))
      paste0(abs(x), "°", dir)
    },
    expand = c(0, 0)
  ) +
  
  # 使用标准 Lancet 配色
  scale_fill_manual(
    name = "ASR Septile with Value Range",
    values = setNames(lancet_colors, quantile_labels),
    na.value = "grey95",
    drop = FALSE,
    breaks = quantile_labels,
    guide = guide_legend(
      title.position = "top",
      title.hjust = 0.5,
      ncol = 1,
      keywidth = unit(0.8, "cm"),
      keyheight = unit(0.4, "cm")
    )
  ) +
  
  # 修改主题
  theme_bw() +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = 16, 
      face = "bold", 
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      hjust = 0.5, 
      size = 12, 
      margin = margin(b = 10)
    ),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 8),
    legend.background = element_rect(fill = "transparent"),
    legend.box.background = element_rect(fill = "transparent", color = NA),
    
    # 移除经纬度网格线
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # 设置背景透明
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA),
    
    # 调整坐标轴
    axis.text = element_text(size = 9, color = "black"),
    axis.title = element_text(size = 10, face = "bold"),
    
    # 面板边框
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  ) +
  
  # 添加标题
  labs(
    title = "Occupational Cancer Deaths in Western Pacific Region (2023)",
    subtitle = "Age-standardized Death Rates per 100,000 population (Septiles)",
    x = "Longitude",
    y = "Latitude"
  )

# 8. 显示地图
print(wp_map_septile)

# 9. 保存地图
ggsave("OC_Map_CAN_1990_2023_Deaths.pdf", 
       wp_map_septile, 
       width = 10,    # 增加宽度以适应西太平洋地区
       height = 8,    # 增加高度以保持比例
       dpi = 600,
       bg = "transparent")


# 1. 准备数据
D1_EAPC_1990_2023 <- GBDeapc(
  data = df %>%
    filter(metric == "Rate") %>%
    filter(cause == "Total cancers") %>%
    filter(age == "Age-standardized") %>%
    filter(sex == "Both") %>%
    filter(between(year, 1990, 2023)) %>%
    filter(measure == "Deaths") %>%
    filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
    )), # 选择地区
  rei = FALSE,
  EAPC_95CI = TRUE,
  digits = 2,
  sep = " to "
)

D1_EAPC_1990_2023 <- distinct(D1_EAPC_1990_2023, location, .keep_all = TRUE)
print(D1_EAPC_1990_2023)

# 输出数据检查
cat("原始数据中国家数量:", nrow(D1_EAPC_1990_2023), "\n")
cat("国家列表:\n")
print(D1_EAPC_1990_2023$location)

# 2. 创建七分位数分组
n_groups <- 7

# 计算七分位点
breaks <- quantile(D1_EAPC_1990_2023$EAPC, 
                   probs = seq(0, 1, length.out = n_groups + 1),
                   na.rm = TRUE)

# 创建分位数标签，显示具体数值范围
quantile_labels <- c()
for(i in 1:n_groups) {
  quantile_labels[i] <- sprintf("Q%d: %.3f-%.3f", 
                                i, breaks[i], breaks[i+1])
}

# 输出七分位数值范围
cat("=== 七分位数值范围 ===\n")
for(i in 1:n_groups) {
  cat(quantile_labels[i], "\n")
}

# 创建分组变量
D1_EAPC_1990_2023$val2 <- cut(D1_EAPC_1990_2023$EAPC,
                              breaks = breaks,
                              labels = quantile_labels,
                              include.lowest = TRUE)

# 3. 扩展国家名称映射表
D1_EAPC_1990_2023 <- D1_EAPC_1990_2023 |>
  mutate(
    map_region = case_when(
      location == "Lao People's Democratic Republic" ~ "Laos",
      location == "Viet Nam" ~ "Vietnam",
      location == "Republic of Korea" ~ "South Korea",
      location == "Micronesia (Federated States of)" ~ "Micronesia",
      location == "Brunei Darussalam" ~ "Brunei",
      location == "Cook Islands" ~ "Cook Islands",
      location == "Northern Mariana Islands" ~ "Northern Mariana Islands",
      location == "American Samoa" ~ "American Samoa",
      location == "Guam" ~ "Guam",
      location == "Tokelau" ~ "Tokelau",
      location == "Niue" ~ "Niue",
      location == "Marshall Islands" ~ "Marshall Islands",
      location == "Palau" ~ "Palau",
      location == "Tuvalu" ~ "Tuvalu",
      location == "Kiribati" ~ "Kiribati",
      location == "Solomon Islands" ~ "Solomon Islands",
      location == "Vanuatu" ~ "Vanuatu",
      location == "Fiji" ~ "Fiji",
      location == "Samoa" ~ "Samoa",
      location == "Tonga" ~ "Tonga",
      location == "Nauru" ~ "Nauru",
      location == "Papua New Guinea" ~ "Papua New Guinea",
      location == "Australia" ~ "Australia",
      location == "New Zealand" ~ "New Zealand",
      location == "Japan" ~ "Japan",
      location == "China" ~ "China",
      location == "Mongolia" ~ "Mongolia",
      location == "Taiwan (Province of China)" ~ "Taiwan",
      location == "Philippines" ~ "Philippines",
      location == "Indonesia" ~ "Indonesia",
      location == "Malaysia" ~ "Malaysia",
      location == "Singapore" ~ "Singapore",
      location == "Cambodia" ~ "Cambodia",
      location == "Thailand" ~ "Thailand",
      location == "Myanmar" ~ "Myanmar",
      TRUE ~ location
    )
  )

cat("\n映射后的国家名称:\n")
print(unique(D1_EAPC_1990_2023$map_region))

# 4. 获取世界地图数据
world_map <- map_data("world")

# 定义西太平洋地区所有国家（使用mapdata包中的标准名称）
wp_countries <- c(
  "American Samoa", "Australia", "Brunei", "Cambodia", "China", 
  "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", 
  "Laos", "Malaysia", "Marshall Islands", "Micronesia", "Mongolia", 
  "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", 
  "Papua New Guinea", "Philippines", "South Korea", "Samoa", "Singapore", 
  "Solomon Islands", "Taiwan", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", 
  "Vietnam", "Thailand", "Myanmar", "Bangladesh", "India", "Sri Lanka",
  "North Korea", "Timor-Leste", "New Caledonia", "French Polynesia"
)

# 筛选西太平洋地区
wp_map_data <- world_map %>%
  filter(region %in% wp_countries)

cat("\n地图数据中的国家数量:", length(unique(wp_map_data$region)), "\n")
cat("地图中国家列表:\n")
print(sort(unique(wp_map_data$region)))

# 5. 合并数据
map_plot_data <- wp_map_data |>
  left_join(D1_EAPC_1990_2023, by = c("region" = "map_region"))

# 检查合并结果
cat("\n合并后有数据的国家数量:", length(unique(map_plot_data$region[!is.na(map_plot_data$val2)])), "\n")
cat("成功匹配的国家:\n")
print(unique(map_plot_data$region[!is.na(map_plot_data$val2)]))

# 6. 定义标准 Lancet 配色（已调换Q6和Q2的颜色）
lancet_palette <- c(
  "#7b95c6",  # 深蓝色
  "#49c2d9",  # 绿色
  "#67a583",  # 青色
  "#d0e2c0",  # 紫色
  "#fded95",  # 橙色
  "#f59c7c",  # 红色
  "#c85e62"   # 深红色
)

# 确保颜色与七分组匹配
if (n_groups <= length(lancet_palette)) {
  lancet_colors <- lancet_palette[1:n_groups]
} else {
  # 如果需要更多颜色，使用颜色插值
  lancet_colors <- colorRampPalette(lancet_palette)(n_groups)
}

# 7. 绘制西太平洋地区地图
wp_map_septile <- ggplot() +
  # 绘制基础地图（所有西太平洋国家轮廓）
  geom_polygon(data = wp_map_data,
               aes(x = long, y = lat, group = group),
               fill = "grey95", color = "grey80", linewidth = 0.2) +
  
  # 绘制有数据的国家（着色）
  geom_polygon(data = map_plot_data[!is.na(map_plot_data$val2), ],
               aes(x = long, y = lat, group = group, fill = val2),
               color = "black", linewidth = 0.3) +
  
  # 关键修改1：使用coord_fixed保持正确的地图比例
  coord_fixed(
    xlim = c(65, 185),
    ylim = c(-50, 60),
    ratio = 1.1  # 调整纵横比，使地图更自然
  ) +
  
  # 关键修改2：使用完整的经度范围
  scale_x_continuous(
    name = "Longitude (°E)",
    breaks = seq(60, 180, by = 30),
    labels = c("60°E", "90°E", "120°E", "150°E", "180°"),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    name = "Latitude",
    breaks = seq(-50, 60, by = 10),
    labels = function(x) {
      dir <- ifelse(x < 0, "S", ifelse(x > 0, "N", ""))
      paste0(abs(x), "°", dir)
    },
    expand = c(0, 0)
  ) +
  
  # 使用标准 Lancet 配色
  scale_fill_manual(
    name = "ASR Septile with Value Range",
    values = setNames(lancet_colors, quantile_labels),
    na.value = "grey95",
    drop = FALSE,
    breaks = quantile_labels,
    guide = guide_legend(
      title.position = "top",
      title.hjust = 0.5,
      ncol = 1,
      keywidth = unit(0.8, "cm"),
      keyheight = unit(0.4, "cm")
    )
  ) +
  
  # 修改主题
  theme_bw() +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = 16, 
      face = "bold", 
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      hjust = 0.5, 
      size = 12, 
      margin = margin(b = 10)
    ),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 8),
    legend.background = element_rect(fill = "transparent"),
    legend.box.background = element_rect(fill = "transparent", color = NA),
    
    # 移除经纬度网格线
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # 设置背景透明
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA),
    
    # 调整坐标轴
    axis.text = element_text(size = 9, color = "black"),
    axis.title = element_text(size = 10, face = "bold"),
    
    # 面板边框
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  ) +
  
  # 添加标题
  labs(
    title = "Occupational Cancer Deaths in Western Pacific Region (2023)",
    subtitle = "Age-standardized Death Rates per 100,000 population (Septiles)",
    x = "Longitude",
    y = "Latitude"
  )

# 8. 显示地图
print(wp_map_septile)

# 9. 保存地图
ggsave("OC_Map_EAPC_1990_2023_Deaths.pdf", 
       wp_map_septile, 
       width = 10,    # 增加宽度以适应西太平洋地区
       height = 8,    # 增加高度以保持比例
       dpi = 600,
       bg = "transparent")
