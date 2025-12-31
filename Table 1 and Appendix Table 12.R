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


########Table 1 Deaths Total########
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


D1_NUM_1990 <- D1_NUM_1990[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_1990$val <- round(D1_NUM_1990$val / 1000,2)  ###取整
D1_NUM_1990$lower <- round(D1_NUM_1990$lower / 1000,2) ###取整
D1_NUM_1990$upper <- round(D1_NUM_1990$upper / 1000,2)  ###取整
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$lower,D1_NUM_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$Num_1990,')',sep = '')  ##95%UI前后加括号             
D1_NUM_1990$Num_1990 <- paste('(',D1_NUM_1990$Num_1990,sep = '')  ##95%UI前后加括号
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$val,D1_NUM_1990$Num_1990,sep = ' ') ##数据和95%UI用空格键连接

D1_NUM_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="2023")  |> 
  filter(measure=="Deaths") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_NUM_2023)


D1_NUM_2023 <- D1_NUM_2023[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_2023$val <- round(D1_NUM_2023$val / 1000,2)  ###取整
D1_NUM_2023$lower <- round(D1_NUM_2023$lower / 1000,2) ###取整
D1_NUM_2023$upper <- round(D1_NUM_2023$upper / 1000,2)  ###取整
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$lower,D1_NUM_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$Num_2023,')',sep = '')  ##95%UI前后加括号             
D1_NUM_2023$Num_2023 <- paste('(',D1_NUM_2023$Num_2023,sep = '')  ##95%UI前后加括号
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$val,D1_NUM_2023$Num_2023,sep = ' ') ##数据和95%UI用空格键连接

D1_ASR_1990 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex=="Both") |> 
  filter(year=="1990")  |> 
  filter(measure=="Deaths") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_ASR_1990)

D1_ASR_1990 <- D1_ASR_1990[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_1990$val <- round(D1_ASR_1990$val,2)  ###取整
D1_ASR_1990$lower <- round(D1_ASR_1990$lower,2)###取整
D1_ASR_1990$upper <- round(D1_ASR_1990$upper,2) ###取整
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$lower,D1_ASR_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$ASR_1990,')',sep = '')  ##95%UI前后加括号             
D1_ASR_1990$ASR_1990 <- paste('(',D1_ASR_1990$ASR_1990,sep = '')  ##95%UI前后加括号
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$val,D1_ASR_1990$ASR_1990,sep = ' ') ##数据和95%UI用空格键连接


D1_ASR_2023 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex=="Both") |> 
  filter(year=="2023")  |> 
  filter(measure=="Deaths") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_ASR_2023)

D1_ASR_2023 <- D1_ASR_2023[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_2023$val <- round(D1_ASR_2023$val,2)  ###取整
D1_ASR_2023$lower <- round(D1_ASR_2023$lower,2)###取整
D1_ASR_2023$upper <- round(D1_ASR_2023$upper,2) ###取整
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$lower,D1_ASR_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_ASR_2023$ASR_2023 <- paste('(',D1_ASR_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$val,D1_ASR_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接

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
  rei = F,
  EAPC_95CI = TRUE,
  digits = 2,
  sep = "-")
head(D1_EAPC_1990_2023)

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

case_1990 <- case_1990[,c(2,9,10,11)]
case_2023 <- case_2023[,c(2,9,10,11)]

names(case_1990) <- c('location','case_1990','upper_1990','lower_1990')
names(case_2023) <- c('location','case_2023','upper_2023','lower_2023')

D1_CAN_1990_2023 <- merge(case_1990, case_2023, by='location')

D1_CAN_1990_2023$val <- (D1_CAN_1990_2023$case_2023-D1_CAN_1990_2023$case_1990)/D1_CAN_1990_2023$case_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$upper <- (D1_CAN_1990_2023$upper_2023-D1_CAN_1990_2023$upper_1990)/D1_CAN_1990_2023$upper_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$lower <- (D1_CAN_1990_2023$lower_2023-D1_CAN_1990_2023$lower_1990)/D1_CAN_1990_2023$lower_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û

D1_CAN_1990_2023 <- distinct(D1_CAN_1990_2023, location, .keep_all = TRUE)
print(D1_CAN_1990_2023)

D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,8,9,10)]  ### 只取需要的变量：地区以及对应的数值
D1_CAN_1990_2023$val <- round(D1_CAN_1990_2023$val,2)  ###取整
D1_CAN_1990_2023$lower <- round(D1_CAN_1990_2023$lower,2)###取整
D1_CAN_1990_2023$upper <- round(D1_CAN_1990_2023$upper,2) ###取整
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$lower,D1_CAN_1990_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_CAN_1990_2023$ASR_2023 <- paste('(',D1_CAN_1990_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$val,D1_CAN_1990_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接





### 数据提取
D1_NUM_1990 <- D1_NUM_1990[,c(1,5)]
D1_ASR_1990 <- D1_ASR_1990[,c(1,5)]
D1_NUM_2023 <- D1_NUM_2023[,c(1,5)]
D1_ASR_2023 <- D1_ASR_2023[,c(1,5)]
D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,5)]
D1_EAPC_1990_2023 <- D1_EAPC_1990_2023[,c(1,9)]

### 数据整合
Deaths_region <- merge(D1_NUM_1990,D1_ASR_1990,by='location')
Deaths_region <- merge(Deaths_region,D1_NUM_2023,by='location')
Deaths_region <- merge(Deaths_region,D1_ASR_2023,by='location')
Deaths_region <- merge(Deaths_region,D1_CAN_1990_2023,by='location')
Deaths_region <- merge(Deaths_region,D1_EAPC_1990_2023,by='location')
write.csv(Deaths_region, "OC_Deaths_region.csv", row.names = FALSE)



########Table 1 DALYs Total########
D1_NUM_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="1990")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_NUM_1990)


D1_NUM_1990 <- D1_NUM_1990[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_1990$val <- round(D1_NUM_1990$val / 1000,2)  ###取整
D1_NUM_1990$lower <- round(D1_NUM_1990$lower / 1000,2) ###取整
D1_NUM_1990$upper <- round(D1_NUM_1990$upper / 1000,2)  ###取整
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$lower,D1_NUM_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$Num_1990,')',sep = '')  ##95%UI前后加括号             
D1_NUM_1990$Num_1990 <- paste('(',D1_NUM_1990$Num_1990,sep = '')  ##95%UI前后加括号
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$val,D1_NUM_1990$Num_1990,sep = ' ') ##数据和95%UI用空格键连接

D1_NUM_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="2023")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_NUM_2023)


D1_NUM_2023 <- D1_NUM_2023[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_2023$val <- round(D1_NUM_2023$val / 1000,2)  ###取整
D1_NUM_2023$lower <- round(D1_NUM_2023$lower / 1000,2) ###取整
D1_NUM_2023$upper <- round(D1_NUM_2023$upper / 1000,2)  ###取整
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$lower,D1_NUM_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$Num_2023,')',sep = '')  ##95%UI前后加括号             
D1_NUM_2023$Num_2023 <- paste('(',D1_NUM_2023$Num_2023,sep = '')  ##95%UI前后加括号
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$val,D1_NUM_2023$Num_2023,sep = ' ') ##数据和95%UI用空格键连接

D1_ASR_1990 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex=="Both") |> 
  filter(year=="1990")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_ASR_1990)

D1_ASR_1990 <- D1_ASR_1990[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_1990$val <- round(D1_ASR_1990$val,2)  ###取整
D1_ASR_1990$lower <- round(D1_ASR_1990$lower,2)###取整
D1_ASR_1990$upper <- round(D1_ASR_1990$upper,2) ###取整
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$lower,D1_ASR_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$ASR_1990,')',sep = '')  ##95%UI前后加括号             
D1_ASR_1990$ASR_1990 <- paste('(',D1_ASR_1990$ASR_1990,sep = '')  ##95%UI前后加括号
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$val,D1_ASR_1990$ASR_1990,sep = ' ') ##数据和95%UI用空格键连接


D1_ASR_2023 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex=="Both") |> 
  filter(year=="2023")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(D1_ASR_2023)

D1_ASR_2023 <- D1_ASR_2023[,c(2,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_2023$val <- round(D1_ASR_2023$val,2)  ###取整
D1_ASR_2023$lower <- round(D1_ASR_2023$lower,2)###取整
D1_ASR_2023$upper <- round(D1_ASR_2023$upper,2) ###取整
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$lower,D1_ASR_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_ASR_2023$ASR_2023 <- paste('(',D1_ASR_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$val,D1_ASR_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接

D1_EAPC_1990_2023 <- GBDeapc(
  data = df %>%
    filter(metric == "Rate") %>%
    filter(cause == "Total cancers") %>%
    filter(age == "Age-standardized") %>%
    filter(sex == "Both") %>%
    filter(between(year, 1990, 2023)) %>%
    filter(measure == "DALYs (Disability-Adjusted Life Years)") %>%
    filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
    )), # 选择地区
  rei = F,
  EAPC_95CI = TRUE,
  digits = 2,
  sep = "-")
head(D1_EAPC_1990_2023)

# 1. 准备数据
case_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="2023")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(case_2023)

case_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex=="Both") |> 
  filter(year=="1990")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location%in%c("American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji", "Guam", "Indonesia", "Japan", "Kiribati", "Lao People's Democratic Republic", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Mongolia", "Nauru", "New Zealand", "Niue", "Northern Mariana Islands", "Palau", "Papua New Guinea", "Philippines", "Republic of Korea", "Samoa", "Singapore", "Solomon Islands", "Taiwan (Province of China)", "Tokelau", "Tonga", "Tuvalu", "Vanuatu", "Viet Nam", "Western Pacific Region"
  )) # 选择地区
colnames(case_1990)

case_1990 <- case_1990[,c(2,9,10,11)]
case_2023 <- case_2023[,c(2,9,10,11)]

names(case_1990) <- c('location','case_1990','upper_1990','lower_1990')
names(case_2023) <- c('location','case_2023','upper_2023','lower_2023')

D1_CAN_1990_2023 <- merge(case_1990, case_2023, by='location')

D1_CAN_1990_2023$val <- (D1_CAN_1990_2023$case_2023-D1_CAN_1990_2023$case_1990)/D1_CAN_1990_2023$case_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$upper <- (D1_CAN_1990_2023$upper_2023-D1_CAN_1990_2023$upper_1990)/D1_CAN_1990_2023$upper_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$lower <- (D1_CAN_1990_2023$lower_2023-D1_CAN_1990_2023$lower_1990)/D1_CAN_1990_2023$lower_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û

D1_CAN_1990_2023 <- distinct(D1_CAN_1990_2023, location, .keep_all = TRUE)
print(D1_CAN_1990_2023)

D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,8,9,10)]  ### 只取需要的变量：地区以及对应的数值
D1_CAN_1990_2023$val <- round(D1_CAN_1990_2023$val,2)  ###取整
D1_CAN_1990_2023$lower <- round(D1_CAN_1990_2023$lower,2)###取整
D1_CAN_1990_2023$upper <- round(D1_CAN_1990_2023$upper,2) ###取整
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$lower,D1_CAN_1990_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_CAN_1990_2023$ASR_2023 <- paste('(',D1_CAN_1990_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$val,D1_CAN_1990_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接





### 数据提取
D1_NUM_1990 <- D1_NUM_1990[,c(1,5)]
D1_ASR_1990 <- D1_ASR_1990[,c(1,5)]
D1_NUM_2023 <- D1_NUM_2023[,c(1,5)]
D1_ASR_2023 <- D1_ASR_2023[,c(1,5)]
D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,5)]
D1_EAPC_1990_2023 <- D1_EAPC_1990_2023[,c(1,9)]

### 数据整合
DALYs_region <- merge(D1_NUM_1990,D1_ASR_1990,by='location')
DALYs_region <- merge(DALYs_region,D1_NUM_2023,by='location')
DALYs_region <- merge(DALYs_region,D1_ASR_2023,by='location')
DALYs_region <- merge(DALYs_region,D1_CAN_1990_2023,by='location')
DALYs_region <- merge(DALYs_region,D1_EAPC_1990_2023,by='location')
write.csv(DALYs_region, "OC_DALYs_region.csv", row.names = FALSE)



########Table 1 Deaths Sex########
D1_NUM_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="1990")  |> 
  filter(measure=="Deaths") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_NUM_1990)


D1_NUM_1990 <- D1_NUM_1990[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_1990$val <- round(D1_NUM_1990$val / 1000,2)  ###取整
D1_NUM_1990$lower <- round(D1_NUM_1990$lower / 1000,2) ###取整
D1_NUM_1990$upper <- round(D1_NUM_1990$upper / 1000,2)  ###取整
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$lower,D1_NUM_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$Num_1990,')',sep = '')  ##95%UI前后加括号             
D1_NUM_1990$Num_1990 <- paste('(',D1_NUM_1990$Num_1990,sep = '')  ##95%UI前后加括号
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$val,D1_NUM_1990$Num_1990,sep = ' ') ##数据和95%UI用空格键连接

D1_NUM_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="2023")  |> 
  filter(measure=="Deaths") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_NUM_2023)


D1_NUM_2023 <- D1_NUM_2023[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_2023$val <- round(D1_NUM_2023$val / 1000,2)  ###取整
D1_NUM_2023$lower <- round(D1_NUM_2023$lower / 1000,2) ###取整
D1_NUM_2023$upper <- round(D1_NUM_2023$upper / 1000,2)  ###取整
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$lower,D1_NUM_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$Num_2023,')',sep = '')  ##95%UI前后加括号             
D1_NUM_2023$Num_2023 <- paste('(',D1_NUM_2023$Num_2023,sep = '')  ##95%UI前后加括号
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$val,D1_NUM_2023$Num_2023,sep = ' ') ##数据和95%UI用空格键连接

D1_ASR_1990 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="1990")  |> 
  filter(measure=="Deaths") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_ASR_1990)

D1_ASR_1990 <- D1_ASR_1990[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_1990$val <- round(D1_ASR_1990$val,2)  ###取整
D1_ASR_1990$lower <- round(D1_ASR_1990$lower,2)###取整
D1_ASR_1990$upper <- round(D1_ASR_1990$upper,2) ###取整
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$lower,D1_ASR_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$ASR_1990,')',sep = '')  ##95%UI前后加括号             
D1_ASR_1990$ASR_1990 <- paste('(',D1_ASR_1990$ASR_1990,sep = '')  ##95%UI前后加括号
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$val,D1_ASR_1990$ASR_1990,sep = ' ') ##数据和95%UI用空格键连接


D1_ASR_2023 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="2023")  |> 
  filter(measure=="Deaths") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_ASR_2023)

D1_ASR_2023 <- D1_ASR_2023[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_2023$val <- round(D1_ASR_2023$val,2)  ###取整
D1_ASR_2023$lower <- round(D1_ASR_2023$lower,2)###取整
D1_ASR_2023$upper <- round(D1_ASR_2023$upper,2) ###取整
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$lower,D1_ASR_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_ASR_2023$ASR_2023 <- paste('(',D1_ASR_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$val,D1_ASR_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接


# 1. 准备数据
case_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="2023")  |> 
  filter(measure=="Deaths") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(case_2023)


case_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="1990")  |> 
  filter(measure=="Deaths") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(case_1990)


case_1990 <- case_1990[,c(3,9,10,11)]
case_2023 <- case_2023[,c(3,9,10,11)]

names(case_1990) <- c('sex','case_1990','upper_1990','lower_1990')
names(case_2023) <- c('sex','case_2023','upper_2023','lower_2023')

D1_CAN_1990_2023 <- merge(case_1990, case_2023, by='sex')

D1_CAN_1990_2023$val <- (D1_CAN_1990_2023$case_2023-D1_CAN_1990_2023$case_1990)/D1_CAN_1990_2023$case_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$upper <- (D1_CAN_1990_2023$upper_2023-D1_CAN_1990_2023$upper_1990)/D1_CAN_1990_2023$upper_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$lower <- (D1_CAN_1990_2023$lower_2023-D1_CAN_1990_2023$lower_1990)/D1_CAN_1990_2023$lower_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û

D1_CAN_1990_2023 <- distinct(D1_CAN_1990_2023, sex, .keep_all = TRUE)
print(D1_CAN_1990_2023)

D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,8,9,10)]  ### 只取需要的变量：地区以及对应的数值
D1_CAN_1990_2023$val <- round(D1_CAN_1990_2023$val,2)  ###取整
D1_CAN_1990_2023$lower <- round(D1_CAN_1990_2023$lower,2)###取整
D1_CAN_1990_2023$upper <- round(D1_CAN_1990_2023$upper,2) ###取整
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$lower,D1_CAN_1990_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_CAN_1990_2023$ASR_2023 <- paste('(',D1_CAN_1990_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$val,D1_CAN_1990_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接



D1_EAPC_1990_2023 <- GBDeapc(
  data = df %>%
    filter(metric == "Rate") %>%
    filter(cause == "Total cancers") %>%
    filter(age == "Age-standardized") %>%
    filter(sex%in%c("Male","Female")) |> 
    filter(between(year, 1990, 2023)) %>%
    filter(measure == "Deaths") %>%
    filter(location=="Western Pacific Region"), # 选择地区
  rei = F,
  EAPC_95CI = TRUE,
  digits = 2,
  sep = "-")
head(D1_EAPC_1990_2023)


### 数据提取
D1_NUM_1990 <- D1_NUM_1990[,c(1,5)]
D1_ASR_1990 <- D1_ASR_1990[,c(1,5)]
D1_NUM_2023 <- D1_NUM_2023[,c(1,5)]
D1_ASR_2023 <- D1_ASR_2023[,c(1,5)]
D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,5)]
D1_EAPC_1990_2023 <- D1_EAPC_1990_2023[,c(3,9)]

### 数据整合
Deaths_sex <- merge(D1_NUM_1990,D1_ASR_1990,by='sex')
Deaths_sex <- merge(Deaths_sex,D1_NUM_2023,by='sex')
Deaths_sex <- merge(Deaths_sex,D1_ASR_2023,by='sex')
Deaths_sex <- merge(Deaths_sex,D1_CAN_1990_2023,by='sex')
Deaths_sex <- merge(Deaths_sex,D1_EAPC_1990_2023,by='sex')
write.csv(Deaths_sex, "OC_Deaths_sex.csv", row.names = FALSE)


########Table 1 DALYs Sex########
########Table 1 DALYs Sex########
D1_NUM_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="1990")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_NUM_1990)


D1_NUM_1990 <- D1_NUM_1990[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_1990$val <- round(D1_NUM_1990$val / 1000,2)  ###取整
D1_NUM_1990$lower <- round(D1_NUM_1990$lower / 1000,2) ###取整
D1_NUM_1990$upper <- round(D1_NUM_1990$upper / 1000,2)  ###取整
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$lower,D1_NUM_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$Num_1990,')',sep = '')  ##95%UI前后加括号             
D1_NUM_1990$Num_1990 <- paste('(',D1_NUM_1990$Num_1990,sep = '')  ##95%UI前后加括号
D1_NUM_1990$Num_1990 <- paste(D1_NUM_1990$val,D1_NUM_1990$Num_1990,sep = ' ') ##数据和95%UI用空格键连接

D1_NUM_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="2023")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_NUM_2023)


D1_NUM_2023 <- D1_NUM_2023[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_NUM_2023$val <- round(D1_NUM_2023$val / 1000,2)  ###取整
D1_NUM_2023$lower <- round(D1_NUM_2023$lower / 1000,2) ###取整
D1_NUM_2023$upper <- round(D1_NUM_2023$upper / 1000,2)  ###取整
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$lower,D1_NUM_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$Num_2023,')',sep = '')  ##95%UI前后加括号             
D1_NUM_2023$Num_2023 <- paste('(',D1_NUM_2023$Num_2023,sep = '')  ##95%UI前后加括号
D1_NUM_2023$Num_2023 <- paste(D1_NUM_2023$val,D1_NUM_2023$Num_2023,sep = ' ') ##数据和95%UI用空格键连接

D1_ASR_1990 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="1990")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_ASR_1990)

D1_ASR_1990 <- D1_ASR_1990[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_1990$val <- round(D1_ASR_1990$val,2)  ###取整
D1_ASR_1990$lower <- round(D1_ASR_1990$lower,2)###取整
D1_ASR_1990$upper <- round(D1_ASR_1990$upper,2) ###取整
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$lower,D1_ASR_1990$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$ASR_1990,')',sep = '')  ##95%UI前后加括号             
D1_ASR_1990$ASR_1990 <- paste('(',D1_ASR_1990$ASR_1990,sep = '')  ##95%UI前后加括号
D1_ASR_1990$ASR_1990 <- paste(D1_ASR_1990$val,D1_ASR_1990$ASR_1990,sep = ' ') ##数据和95%UI用空格键连接


D1_ASR_2023 <- df |>
  filter(metric=="Rate") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="Age-standardized") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="2023")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(D1_ASR_2023)

D1_ASR_2023 <- D1_ASR_2023[,c(3,9,10,11)]  ### 只取需要的变量：地区以及对应的数值
D1_ASR_2023$val <- round(D1_ASR_2023$val,2)  ###取整
D1_ASR_2023$lower <- round(D1_ASR_2023$lower,2)###取整
D1_ASR_2023$upper <- round(D1_ASR_2023$upper,2) ###取整
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$lower,D1_ASR_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_ASR_2023$ASR_2023 <- paste('(',D1_ASR_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_ASR_2023$ASR_2023 <- paste(D1_ASR_2023$val,D1_ASR_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接


# 1. 准备数据
case_2023 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="2023")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(case_2023)


case_1990 <- df |>
  filter(metric=="Number") |> # 选择Number
  filter(cause=="Total cancers") |> 
  filter(age=="All ages") |> 
  filter(sex%in%c("Male","Female")) |> 
  filter(year=="1990")  |> 
  filter(measure=="DALYs (Disability-Adjusted Life Years)") |> 
  filter(location=="Western Pacific Region") # 选择地区
colnames(case_1990)


case_1990 <- case_1990[,c(3,9,10,11)]
case_2023 <- case_2023[,c(3,9,10,11)]

names(case_1990) <- c('sex','case_1990','upper_1990','lower_1990')
names(case_2023) <- c('sex','case_2023','upper_2023','lower_2023')

D1_CAN_1990_2023 <- merge(case_1990, case_2023, by='sex')

D1_CAN_1990_2023$val <- (D1_CAN_1990_2023$case_2023-D1_CAN_1990_2023$case_1990)/D1_CAN_1990_2023$case_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$upper <- (D1_CAN_1990_2023$upper_2023-D1_CAN_1990_2023$upper_1990)/D1_CAN_1990_2023$upper_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û
D1_CAN_1990_2023$lower <- (D1_CAN_1990_2023$lower_2023-D1_CAN_1990_2023$lower_1990)/D1_CAN_1990_2023$lower_1990*100  ### »ñÈ¡ÎÒÃÇµÄ½á¹û

D1_CAN_1990_2023 <- distinct(D1_CAN_1990_2023, sex, .keep_all = TRUE)
print(D1_CAN_1990_2023)

D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,8,9,10)]  ### 只取需要的变量：地区以及对应的数值
D1_CAN_1990_2023$val <- round(D1_CAN_1990_2023$val,2)  ###取整
D1_CAN_1990_2023$lower <- round(D1_CAN_1990_2023$lower,2)###取整
D1_CAN_1990_2023$upper <- round(D1_CAN_1990_2023$upper,2) ###取整
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$lower,D1_CAN_1990_2023$upper,sep = '-') ## 用-连接95%UI上下数值
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$ASR_2023,')',sep = '')  ##95%UI前后加括号             
D1_CAN_1990_2023$ASR_2023 <- paste('(',D1_CAN_1990_2023$ASR_2023,sep = '')  ##95%UI前后加括号
D1_CAN_1990_2023$ASR_2023 <- paste(D1_CAN_1990_2023$val,D1_CAN_1990_2023$ASR_2023,sep = ' ') ##数据和95%UI用空格键连接



D1_EAPC_1990_2023 <- GBDeapc(
  data = df %>%
    filter(metric == "Rate") %>%
    filter(cause == "Total cancers") %>%
    filter(age == "Age-standardized") %>%
    filter(sex%in%c("Male","Female")) |> 
    filter(between(year, 1990, 2023)) %>%
    filter(measure == "DALYs (Disability-Adjusted Life Years)") %>%
    filter(location=="Western Pacific Region"), # 选择地区
  rei = F,
  EAPC_95CI = TRUE,
  digits = 2,
  sep = "-")
head(D1_EAPC_1990_2023)


### 数据提取
D1_NUM_1990 <- D1_NUM_1990[,c(1,5)]
D1_ASR_1990 <- D1_ASR_1990[,c(1,5)]
D1_NUM_2023 <- D1_NUM_2023[,c(1,5)]
D1_ASR_2023 <- D1_ASR_2023[,c(1,5)]
D1_CAN_1990_2023 <- D1_CAN_1990_2023[,c(1,5)]
D1_EAPC_1990_2023 <- D1_EAPC_1990_2023[,c(3,9)]

### 数据整合
DALYs_sex <- merge(D1_NUM_1990,D1_ASR_1990,by='sex')
DALYs_sex <- merge(DALYs_sex,D1_NUM_2023,by='sex')
DALYs_sex <- merge(DALYs_sex,D1_ASR_2023,by='sex')
DALYs_sex <- merge(DALYs_sex,D1_CAN_1990_2023,by='sex')
DALYs_sex <- merge(DALYs_sex,D1_EAPC_1990_2023,by='sex')
write.csv(DALYs_sex, "OC_DALYs_sex.csv", row.names = FALSE)