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


##########BAPC预测##########
library(easyGBDR)
library(data.table)
library(INLA)
library(dplyr)

########读取数据########
df1 <- GBDread(folder=T,foldername ="E:/OC/Data/BPAC" )

df1 <- df1 %>%
  mutate(location = ifelse(location == "Western Pacific Region", "Global", location))

unique_variable <- list(measure=unique(df1$measure),
                        location=unique(df1$location),
                        sex=unique(df1$sex),
                        age=unique(df1$age),
                        cause=unique(df1$cause),
                        rei=unique(df1$rei),
                        metric=unique(df1$metric),
                        year=unique(df1$year))
unique_variable



# 构建bapc模型
bapc_result2 <- GBDbapc_prediction(
  data=df1,
  measure_name = c("Deaths","DALYs (Disability-Adjusted Life Years)"),
  cause_name="Total cancers",
  location_name= c("Global","China","Australia","Singapore","Viet Nam","Republic of Korea","Japan","Solomon Islands"),
  rei_name="Occupational risks",
  By_sex=T,
  predyear=2035,
  full_age_adjusted=F,
  rate_lessen=NULL
)


write.csv(bapc_result2$all_age_projection, 
          file = "OC_BAPC_all_age_projection.csv", 
          row.names = FALSE)

write.csv(bapc_result2$Age_standardized_projection, 
          file = "OC_BAPC_all_age_standardized_projection.csv", 
          row.names = FALSE)
write.csv(bapc_result2$age_specific_projection, 
          file = "OC_BAPC_all_age_specific_projection.csv", 
          row.names = FALSE)
write.csv(bapc_result2$ASR, 
          file = "OC_BAPC_ASR_specific_projection.csv", 
          row.names = FALSE)



library(ggplot2)
Result1 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "sex",
  sex_name = c("Both","Male","Female"),
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  location_name = "Global"
) + 
  facet_wrap(vars(sex), ncol = 3)  # 将 ncol = 1 改为 ncol = 3
ggsave("OC_DALYs_sex_ASR.pdf", plot = Result1, width = 8, height = 6, units = "in")




Result2 <- ggprediction_age_number(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "sex",
  sex_name = c("Both","Male","Female"),
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  location_name = "Global"
) + 
  facet_wrap(vars(sex), ncol = 3)  # 将 ncol = 1 改为 ncol = 3
ggsave("OC_DALYs_sex_NUM.pdf", plot = Result2, width = 8, height = 6, units = "in")

Result3 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "sex",
  sex_name = c("Both","Male","Female"),
  measure_name = "Deaths",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  location_name = "Global"
) + 
  facet_wrap(vars(sex), ncol = 3)  # 将 ncol = 1 改为 ncol = 3
ggsave("OC_Deaths_sex_ASR.pdf", plot = Result3, width = 8, height = 6, units = "in")

Result4 <- ggprediction_age_number(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "sex",
  sex_name = c("Both","Male","Female"),
  measure_name = "Deaths",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  location_name = "Global"
) + 
  facet_wrap(vars(sex), ncol = 3)  # 将 ncol = 1 改为 ncol = 3
ggsave("OC_Deaths_sex_NUM.pdf", plot = Result4, width = 8, height = 6, units = "in")





Result5 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "location",
  location_name = c("Global","China","Australia","Singapore","Viet Nam","Republic of Korea","Japan"),
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  sex_name = "Male"
) 
ggsave("OC_DALYs_sex_Country_Male.pdf", plot = Result5, width = 8, height = 6, units = "in")

Result6 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "location",
  location_name = c("Global","China","Australia","Singapore","Viet Nam","Republic of Korea","Japan"),
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  sex_name = "Female"
) 
ggsave("OC_DALYs_Country_Female.pdf", plot = Result6, width = 8, height = 6, units = "in")


Result10 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "location",
  location_name = c("Global","China","Australia","Singapore","Viet Nam","Republic of Korea","Japan"),
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  sex_name = "Both"
) 
ggsave("OC_DALYs_Country_Both.pdf", plot = Result10, width = 8, height = 6, units = "in")






Result7 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "location",
  location_name = c("Global","China","Australia","Singapore","Viet Nam","Republic of Korea","Japan"),
  measure_name = "Deaths",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  sex_name = "Male"
) 
ggsave("OC_Deaths_Country_Male.pdf", plot = Result7, width = 8, height = 6, units = "in")



Result8 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "location",
  location_name = c("Global","China","Australia","Singapore","Viet Nam","Republic of Korea","Japan"),
  measure_name = "Deaths",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  sex_name = "Female"
) 
ggsave("OC_Deaths_Country_Female.pdf", plot = Result8, width = 8, height = 6, units = "in")




Result9 <- ggprediction_ASR(
  data = bapc_result2,
  CI = T, 
  predict_start = 2023,
  group_name = "location",
  location_name = c("Global","China","Australia","Singapore","Viet Nam","Republic of Korea","Japan"),
  measure_name = "Deaths",
  cause_name = "Total cancers",
  rei_name = "Occupational risks",
  sex_name = "Both"
) 
ggsave("OC_Deaths_Country_Both.pdf", plot = Result9, width = 8, height = 6, units = "in")
