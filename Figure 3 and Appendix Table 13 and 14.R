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


########Figure 1 Deaths AAPC Total########
D1_NUM_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="1990")  |> 
  filter(measure=="Deaths") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_NUM_1990)


# 假设你已经加载了 dplyr 包
library(dplyr)
library(ggplot2)
library(ggsci)

AAPC_data1 <- df |>
  filter(cause == "Total cancers") |>
  filter(age %in% c("All ages", "Age-standardized")) |>
  filter(year %in% 1990:2023) |>
  filter(measure == "Deaths") |>
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(AAPC_data1)


AAPC_factor_Deaths_result1 <- GBDASR_aapc(data=AAPC_data1,
                                          model="ln",
                                          joinpoints = 5, 
                                          rei_included=T,
                                          CI=TRUE,
                                          digits=2,
                                          sep = ' to ',
                                          constant_variance=F)

AAPC_factor_Deaths_all<-AAPC_factor_Deaths_result1$AAPC
write.csv(AAPC_factor_Deaths_all,"OC_AAPC_Deaths_all.csv",row.names=F)

AAPC_data2 <- df |>
  filter(cause == "Total cancers") |>
  filter(age %in% c("All ages", "Age-standardized")) |>
  filter(year %in% 1990:2023) |>
  filter(measure == "DALYs (Disability-Adjusted Life Years)") |>
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(AAPC_data2)

AAPC_factor_DALYs_result1 <- GBDASR_aapc(data=AAPC_data2,
                                         model="ln",
                                         joinpoints = 5, 
                                         rei_included=T,
                                         CI=TRUE,
                                         digits=2,
                                         sep = ' to ',
                                         constant_variance=F)

AAPC_factor_DALYs_all<-AAPC_factor_DALYs_result1$AAPC
write.csv(AAPC_factor_DALYs_all,"OC_AAPC_DALYs_all.csv",row.names=F)



fig1 <- ggjoinpoint_compare(
  data=AAPC_factor_Deaths_result1, #假设存在数据temp含有五个SDI地区
  group_name = "sex",
  location_name="Western Pacific Region",
  measure_name = "Deaths",
  cause_name="Total cancers",
  sex_name=c("Both","Male","Female"),
  age_name = "Age-standardized",
  rei_name="Occupational risks",
  facet_name="Western pacific region deaths and temporal trends of total cancers",
  color_name = pal_lancet("lanonc")(9)[1:3], # color_name个数要和你比较的组数对应
  shape_name = c(14, 15, 16),# shape_name个数要和你比较的组数对应
  line_size = 1,
)
fig1
ggsave("OC_AAPC_WPG_Deaths_sex.pdf",fig1,width=8,height=6,dpi=600)


fig2 <- ggjoinpoint_compare(
  data=AAPC_factor_DALYs_result1, #假设存在数据temp含有五个SDI地区
  group_name = "sex",
  location_name="Western Pacific Region",
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name="Total cancers",
  sex_name=c("Both","Male","Female"),
  age_name = "Age-standardized",
  rei_name="Occupational risks",
  facet_name="Western pacific region DALYs and temporal trends of total cancers",
  color_name = pal_lancet("lanonc")(9)[1:3], # color_name个数要和你比较的组数对应
  shape_name = c(14, 15, 16),# shape_name个数要和你比较的组数对应
  line_size = 1,
)
fig2
ggsave("OC_AAPC_WPG_DALYs_sex.pdf",fig2,width=8,height=6,dpi=600)



fig3 <- ggjoinpoint_compare(
  data=AAPC_factor_Deaths_result1, #假设存在数据temp含有五个SDI地区
  group_name = "location",
  location_name=c("Kiribati", "Solomon Islands","Viet Nam"),
  measure_name = "Deaths",
  cause_name="Total cancers",
  sex_name="Both",
  age_name = "Age-standardized",
  rei_name="Occupational risks",
  facet_name="Western pacific region deaths and temporal trends of total cancers by location",
  color_name = pal_lancet("lanonc")(9)[1:3], # color_name个数要和你比较的组数对应
  shape_name = c(14, 15, 16),# shape_name个数要和你比较的组数对应
  line_size = 1,
)
fig3
ggsave("OC_AAPC_WPG_Deaths_3top_increase_location.pdf",fig3,width=8,height=6,dpi=600)

fig4 <- ggjoinpoint_compare(
  data=AAPC_factor_Deaths_result1, #假设存在数据temp含有五个SDI地区
  group_name = "location",
  location_name=c("Singapore", "Guam","American Samoa"),
  measure_name = "Deaths",
  cause_name="Total cancers",
  sex_name="Both",
  age_name = "Age-standardized",
  rei_name="Occupational risks",
  facet_name="Western pacific region deaths and temporal trends of total cancers by location",
  color_name = pal_lancet("lanonc")(9)[1:3], # color_name个数要和你比较的组数对应
  shape_name = c(14, 15, 16),# shape_name个数要和你比较的组数对应
  line_size = 1,
)
fig4
ggsave("OC_AAPC_WPG_Deaths_3top_decrease_location.pdf",fig4,width=8,height=6,dpi=600)



fig5 <- ggjoinpoint_compare(
  data=AAPC_factor_DALYs_result1, #假设存在数据temp含有五个SDI地区
  group_name = "location",
  location_name=c("Solomon Islands", "Kiribati","Viet Nam"),
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name="Total cancers",
  sex_name="Both",
  age_name = "Age-standardized",
  rei_name="Occupational risks",
  facet_name="Western pacific region deaths and temporal trends of total cancers by location",
  color_name = pal_lancet("lanonc")(9)[1:3], # color_name个数要和你比较的组数对应
  shape_name = c(14, 15, 16),# shape_name个数要和你比较的组数对应
  line_size = 1,
)
fig5
ggsave("OC_AAPC_WPG_DALYs_3top_increase_location.pdf",fig5,width=8,height=6,dpi=600)

fig6 <- ggjoinpoint_compare(
  data=AAPC_factor_DALYs_result1, #假设存在数据temp含有五个SDI地区
  group_name = "location",
  location_name=c("Singapore", "Australia","Guam"),
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name="Total cancers",
  sex_name="Both",
  age_name = "Age-standardized",
  rei_name="Occupational risks",
  facet_name="Western pacific region deaths and temporal trends of total cancers by location",
  color_name = pal_lancet("lanonc")(9)[1:3], # color_name个数要和你比较的组数对应
  shape_name = c(14, 15, 16),# shape_name个数要和你比较的组数对应
  line_size = 1,
)
fig6
ggsave("OC_AAPC_WPG_DALYs_3top_decrease_location.pdf",fig6,width=8,height=6,dpi=600)
