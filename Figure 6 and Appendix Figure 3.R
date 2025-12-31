setwd("E:/OC/Results")

library(easyGBDR)
GBD_edition(2023)
library(ggplot2)
library(dplyr)
library(data.table)

######危险因素排序######

library(easyGBDR)
library(data.table)
library(dplyr)
library(ggplot2)
GBD_edition(2023)

Rank <- GBDread_csv(file = "E:/OC/Data/Rank.csv")

unique_variable <- list(Population=unique(Rank$Population),
                        Location=unique(Rank$Location),
                        Year=unique(Rank$Year),
                        Age=unique(Rank$Age),
                        Sex=unique(Rank$Sex),
                        Cause=unique(Rank$Cause),
                        Risk=unique(Rank$Risk),
                        Measure=unique(Rank$Measure))
unique_variable


# 筛选数据
Rank_Deaths_Global_Both <- Rank |>
  filter(Sex == "Both") |> 
  filter(Year %in% c("1990", "2000", "2010", "2023")) |> 
  filter(Measure == "Deaths")

# 排序和排名 - 使用正确的函数名 dense_rank()
Rank_Deaths_Global_Both <- Rank_Deaths_Global_Both %>%
  group_by(Year) %>%  # 按年份分组
  mutate(rank = dense_rank(desc(Value))) %>%  # 注意：小写r的dense_rank()
  arrange(Year, desc(Value))  # 按年份和Value排序

# 获取1990年的排序
sort_1990_Both <- subset(Rank_Deaths_Global_Both, Year == "1990")
sort_1990_Both <- sort_1990_Both[order(sort_1990_Both$rank), ]  # 改为小写 rank
cause_Both_order <- sort_1990_Both$Risk
cause_Both_order <- rev(cause_Both_order)

# 修正这里：使用实际存在的年份2023，而不是2021
year_order <- c("1990", "2000", "2010", "2023")

# 设置因子水平
Rank_Deaths_Global_Both$Risk <- factor(Rank_Deaths_Global_Both$Risk, levels = cause_Both_order)
Rank_Deaths_Global_Both$Year <- factor(Rank_Deaths_Global_Both$Year, levels = year_order)

# 按排名排序
Rank_Deaths_Global_Both <- Rank_Deaths_Global_Both[order(Rank_Deaths_Global_Both$rank), ]

p1 <- ggplot(Rank_Deaths_Global_Both, aes(x = Year, y = Risk, fill = rank)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = rank), 
            vjust = 0.5,  # 居中显示
            color = "white",
            size = 3.5,
            fontface = "bold") +
  scale_fill_gradientn(
    colors = c(
      "#7C0A02",  # 深红 - 最高优先级/最差排名
      "#ED0000",  # 红色
      "#FDAF91",  # 橙红
      "#F7E64F",  # 黄色
      "#42B540",  # 绿色
      "#0099B4",  # 青蓝  
      "#00468B"   # 深蓝 - 最低优先级/最好排名
    ),
    name = "Rank",
    guide = guide_colorbar(
      barwidth = 0.8,
      barheight = 15,
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  labs(
    title = "Changes in Occupational Cancer Risk Rankings (1990-2023)",
    subtitle = "Both Sexes, All Ages",
    x = "Year", 
    y = "Risk Factors"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 10),
    axis.text.y = element_text(size = 9),
    axis.title.x = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 11, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 11),
    legend.position = "right",
    panel.grid = element_blank()
  )

# 显示图形
print(p1)

# 保存图形（建议增加高度以显示所有风险因素）
ggsave("Rank_Deaths_Both.pdf", 
       plot = p1, 
       width = 8, 
       height = 10,  # 增加高度以确保所有标签清晰显示
       dpi = 600)


# 筛选数据
Rank_Deaths_Global_Both <- Rank |>
  filter(Sex == "Male") |> 
  filter(Year %in% c("1990", "2000", "2010", "2023")) |> 
  filter(Measure == "Deaths")

# 排序和排名 - 使用正确的函数名 dense_rank()
Rank_Deaths_Global_Both <- Rank_Deaths_Global_Both %>%
  group_by(Year) %>%  # 按年份分组
  mutate(rank = dense_rank(desc(Value))) %>%  # 注意：小写r的dense_rank()
  arrange(Year, desc(Value))  # 按年份和Value排序

# 获取1990年的排序
sort_1990_Both <- subset(Rank_Deaths_Global_Both, Year == "1990")
sort_1990_Both <- sort_1990_Both[order(sort_1990_Both$rank), ]  # 改为小写 rank
cause_Both_order <- sort_1990_Both$Risk
cause_Both_order <- rev(cause_Both_order)

# 修正这里：使用实际存在的年份2023，而不是2021
year_order <- c("1990", "2000", "2010", "2023")

# 设置因子水平
Rank_Deaths_Global_Both$Risk <- factor(Rank_Deaths_Global_Both$Risk, levels = cause_Both_order)
Rank_Deaths_Global_Both$Year <- factor(Rank_Deaths_Global_Both$Year, levels = year_order)

# 按排名排序
Rank_Deaths_Global_Both <- Rank_Deaths_Global_Both[order(Rank_Deaths_Global_Both$rank), ]

p1 <- ggplot(Rank_Deaths_Global_Both, aes(x = Year, y = Risk, fill = rank)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = rank), 
            vjust = 0.5,  # 居中显示
            color = "white",
            size = 3.5,
            fontface = "bold") +
  scale_fill_gradientn(
    colors = c(
      "#7C0A02",  # 深红 - 最高优先级/最差排名
      "#ED0000",  # 红色
      "#FDAF91",  # 橙红
      "#F7E64F",  # 黄色
      "#42B540",  # 绿色
      "#0099B4",  # 青蓝  
      "#00468B"   # 深蓝 - 最低优先级/最好排名
    ),
    name = "Rank",
    guide = guide_colorbar(
      barwidth = 0.8,
      barheight = 15,
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  labs(
    title = "Changes in Occupational Cancer Risk Rankings (1990-2023)",
    subtitle = "Both Sexes, All Ages",
    x = "Year", 
    y = "Risk Factors"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 10),
    axis.text.y = element_text(size = 9),
    axis.title.x = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 11, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 11),
    legend.position = "right",
    panel.grid = element_blank()
  )

# 显示图形
print(p1)

# 保存图形（建议增加高度以显示所有风险因素）
ggsave("Rank_Deaths_Male.pdf", 
       plot = p1, 
       width = 8, 
       height = 10,  # 增加高度以确保所有标签清晰显示
       dpi = 600)





# 筛选数据
Rank_Deaths_Global_Both <- Rank |>
  filter(Sex == "Female") |> 
  filter(Year %in% c("1990", "2000", "2010", "2023")) |> 
  filter(Measure == "Deaths")

# 排序和排名 - 使用正确的函数名 dense_rank()
Rank_Deaths_Global_Both <- Rank_Deaths_Global_Both %>%
  group_by(Year) %>%  # 按年份分组
  mutate(rank = dense_rank(desc(Value))) %>%  # 注意：小写r的dense_rank()
  arrange(Year, desc(Value))  # 按年份和Value排序

# 获取1990年的排序
sort_1990_Both <- subset(Rank_Deaths_Global_Both, Year == "1990")
sort_1990_Both <- sort_1990_Both[order(sort_1990_Both$rank), ]  # 改为小写 rank
cause_Both_order <- sort_1990_Both$Risk
cause_Both_order <- rev(cause_Both_order)

# 修正这里：使用实际存在的年份2023，而不是2021
year_order <- c("1990", "2000", "2010", "2023")

# 设置因子水平
Rank_Deaths_Global_Both$Risk <- factor(Rank_Deaths_Global_Both$Risk, levels = cause_Both_order)
Rank_Deaths_Global_Both$Year <- factor(Rank_Deaths_Global_Both$Year, levels = year_order)

# 按排名排序
Rank_Deaths_Global_Both <- Rank_Deaths_Global_Both[order(Rank_Deaths_Global_Both$rank), ]

p1 <- ggplot(Rank_Deaths_Global_Both, aes(x = Year, y = Risk, fill = rank)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = rank), 
            vjust = 0.5,  # 居中显示
            color = "white",
            size = 3.5,
            fontface = "bold") +
  scale_fill_gradientn(
    colors = c(
      "#7C0A02",  # 深红 - 最高优先级/最差排名
      "#ED0000",  # 红色
      "#FDAF91",  # 橙红
      "#F7E64F",  # 黄色
      "#42B540",  # 绿色
      "#0099B4",  # 青蓝  
      "#00468B"   # 深蓝 - 最低优先级/最好排名
    ),
    name = "Rank",
    guide = guide_colorbar(
      barwidth = 0.8,
      barheight = 15,
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  labs(
    title = "Changes in Occupational Cancer Risk Rankings (1990-2023)",
    subtitle = "Both Sexes, All Ages",
    x = "Year", 
    y = "Risk Factors"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 10),
    axis.text.y = element_text(size = 9),
    axis.title.x = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 11, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 11),
    legend.position = "right",
    panel.grid = element_blank()
  )

# 显示图形
print(p1)

# 保存图形（建议增加高度以显示所有风险因素）
ggsave("Rank_Deaths_Female.pdf", 
       plot = p1, 
       width = 8, 
       height = 10,  # 增加高度以确保所有标签清晰显示
       dpi = 600)
