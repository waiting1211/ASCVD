setwd("C:/Users/Administrator/Nutstore/1/早发ASCVD-GBD")
library(tidyverse)
library(data.table)
# 读取并合并三个数据
# 疾病负担数据
burden <- read.csv("ASCVD.csv",header = T)
burden <- burden |>
  filter(age!="Age-standardized")
# sdi 数据
sdi <- read.csv(" 各国各年份 SDI(已校对).csv",header = T,check.names = F)
sdi <- sdi |> # 宽数据转为长数据
  pivot_longer(cols = `1990`:`2021`,names_to = "year") |>
  rename(sdi=value) |>
  select(location,year,sdi)
sdi$year <- as.integer(sdi$year)
# 匹配 sdi 与疾病负担, 生成 data
data <- left_join(burden,sdi,by=c("location","year"))
# 读取人口数据
dir <- "C:/Users/Administrator/Nutstore/1/早发ASCVD-GBD/GBD 人口数据"
files <- list.files(dir,
                    pattern = ".CSV",
                    full.names = T)
pop <- map_dfr(files,read.csv)
pop <- pop |>
  select(location_name,sex_name,age_group_name,year_id,metric_name,val)
colnames(pop) <- c("location","sex","age","year","metric","val")
pop$sex[pop$sex=="male"] <- "Male"
pop$sex[pop$sex=="female"] <- "Female"
pop$sex[pop$sex=="both"] <- "Both"
pop <- pop |>
  filter(age=="All Ages") |>
  select("location","sex","year","val") |>
  rename(pop=val)
# 合并人口数据, 生成 mydata
mydata <- left_join(data,pop,
                    by=c("location","sex","year"))
# 挑选 all ages rate 数据写出
df <- mydata |>
  filter(metric=="Rate") |>
  filter(location!="Georgia") |>
  arrange(year,sdi) |>
  mutate(se=(upper-lower)/1.96/2) |> # 生成 se
  group_by(year) |>
  mutate(order=1:203)# 生成 order，这里为什么是 203？
# write.csv(df,"df.csv",row.names = F)
#输入 template 模板 validate 并且 export:  https://www.who.int/data/inequality-monitor									

#将数据导入数据计算健康不公平:https://www.who.int/data/inequality-monitor	

# 计算总人口
a <- mydata |>
  filter(metric=="Number") |>
  group_by(year) |>
  summarise(sum=sum(pop))
pop1990 <- a$sum[1]
pop2019 <- a$sum[2]
# 计算加权次序
rank <- mydata |>
  mutate(pop_global=ifelse(year==1990,pop1990,pop2021)) |>
  group_by(year,metric) |>
  mutate(cummu=cumsum(pop)) |> # 计算累积人口
  mutate(half=pop/2) |> # 计算该国家人口的一半
  mutate(midpoint=cummu-half) |> # 累积人口减去该国家人口一半即为人口中点
  mutate(weight_order=midpoint/pop_global) # 人口中点与总人口相比即为加权秩次

temp1 <- rank |>
  filter(metric=="Rate") |>
  filter(year==1990)
temp2 <- rank |>
  filter(metric=="Rate") |>
  filter(year==2021)
# 计算斜度指数
fit1 <- lm(data = temp1,val~weight_order)
coef(fit1)
confint(fit1)

fit2 <- lm(data = temp2,val~weight_order)
coef(fit2)
confint(fit2)