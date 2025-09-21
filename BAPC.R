library(BAPC)
library(INLA)
library(data.table)
library(tidyverse)
library(dplyr)
library(ggplot2)
library(epitools)
library(reshape2)

ASCVD <-  read.csv('ASCVD_predict.csv')

age_stand <- read.csv('GBD2021 world population age standard.csv')[-c(1:3),] ## 把标准化人口中的`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据去除
rownames(age_stand) <- 1:nrow(age_stand) ## 对行名重新命名成1-21

unique(ASCVD$age)


## sub函数：将年龄的label,比如"15-19 years"转换成“15 to 19”,以匹配人口学数据和疾病数据
ASCVD <- ASCVD %>% mutate(age=sub('-',replacement = ' to ', age)) %>% 
  mutate(age=sub(' years',replacement = '', age)) %>% 
  mutate(age=sub(' year',replacement = '', age)) %>% 
  mutate(age=sub('95\\+',replacement = '95 plus', age)) %>% 
  mutate(age=sub('Age to standardized',replacement = 'Age-standardized', age)) %>% 
  mutate(age=sub('<5',replacement = 'Under 5', age)) %>% 
  filter(val>0)
unique(ASCVD$age)

#### 疾病真实的年龄结构
ages <- c("20 to 24", "25 to 29",
          "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54")

#### 调取标准人口百分比用
ages_2 <- c("<1 year","1 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
            "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59",
            "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", "85 to 89",
            "90 to 94", "95 plus")

####  预测的年龄结构
ages_3 <- c("0 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
            "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54")

## age_stand$std_population[1:2] %>% as.numeric() %>% sum() 取前面3行转换成数值变量并进行求和
## age_stand$std_population[3:21] %>% as.numeric() 取第3列到第21列转换成数值变量
wstand <- c(age_stand$std_population[1:2] %>% as.numeric() %>% sum(),
            age_stand$std_population[3:21] %>% as.numeric())/sum(age_stand$std_population[1:21])

wstand

#分别提取男性和女性ASCVD发病数据

#首先提取男性ASCVD发病数据

### for incidence for Male and female
## 获取男性，全球，不同年龄组的发病数
ASCVD_Male_incidence <- ASCVD %>% filter(age %in% ages &
                                     sex == 'Male' &
                                     metric == 'Number' &
                                     measure == 'Incidence' &
                                     location== 'Global')

ASCVD_Male_incidence_n <- reshape2::dcast(data = ASCVD_Male_incidence, year~age, value.var = "val") ## dcast的表达式：~的左边是行名，右边是列名，可以理解成是两个变量的多分类表格

##### 扩展数据，将其年龄扩展成20个年龄段（也可以不扩展），和norpred不同，列名为年龄，行名为年份
ASCVD_Male_incidence_n[,'0 to 4'] <- 0
ASCVD_Male_incidence_n[,'5 to 9'] <- 0
ASCVD_Male_incidence_n[,'10 to 14'] <- 0
ASCVD_Male_incidence_n[,'15 to 19'] <- 0

ASCVD_Male_incidence_n <- ASCVD_Male_incidence_n %>% 
  arrange(year) ### 将数据按照year大小进行排列

rownames(ASCVD_Male_incidence_n) <- ASCVD_Male_incidence_n$year ## 对行名重新命名
ASCVD_Male_incidence_n <- ASCVD_Male_incidence_n[,-1]  ### 去除第一列变量year
ASCVD_Male_incidence_n <- ASCVD_Male_incidence_n %>% 
  apply(c(1,2), as.numeric) %>% 
  apply(c(1,2), round) %>% 
  as.data.frame()  %>% 
  selASCVDt(ages_3)### 将数据转换成数值型,然后取整，并将列名重新按照ages_3进行排列

### 整理女性数据
ASCVD_Female_incidence <- ASCVD %>% filter(age %in% ages &
                                       sex == 'Female' &
                                       metric == 'Number' &
                                       measure == 'Incidence' &
                                       location== 'Global')


ASCVD_Female_incidence_n <- reshape2::dcast(data = ASCVD_Female_incidence, year~age, value.var = "val")  ## dcast的表达式：~的左边是行名，右边是列名，可以理解成是两个变量的多分类表格
##### 扩展数据，将其年龄扩展成20个年龄段(可以根据自己的需要，年龄分组数不受限制)，和norpred不同，列名为年龄，行名为年份
ASCVD_Female_incidence_n[,'0 to 4'] <- 0
ASCVD_Female_incidence_n[,'5 to 9'] <- 0
ASCVD_Female_incidence_n[,'10 to 14'] <- 0
ASCVD_Female_incidence_n[,'15 to 19'] <- 0

ASCVD_Female_incidence_n <- ASCVD_Female_incidence_n %>% 
  arrange(year)  ## 将数据按照year大小进行排列 

rownames(ASCVD_Female_incidence_n) <- ASCVD_Female_incidence_n$year  ## 对行名重新命名
ASCVD_Female_incidence_n <- ASCVD_Female_incidence_n[,-1] ### 去除第一列变量year
ASCVD_Female_incidence_n <- ASCVD_Female_incidence_n %>% 
  apply(c(1,2), as.numeric) %>% 
  apply(c(1,2), round) %>% 
  as.data.frame()  %>%
  selASCVDt(ages_3) ## 将数据转换成数值型,然后取整，并将列名重新按照ages_3进行排列
head(ASCVD_Female_incidence_n)

##### 读取人口学数据
dirname <- dir("GBD_Population") ## 读取 GBD_Population文件夹下面的文件名
file <- paste0(getwd(),"/GBD_Population/",dirname) ## 将路径和文件名相连，方便后面读取这个文件
var_name <- c('location_id',"location_name","sex_name","year_id","age_group_name","val") ## 用来提取population里需要的变量

GBD_population  <-  as.data.frame(matrix(nrow=0,ncol=length(var_name))) ## 建立一个0行，length(var_name)列的数据框
names(GBD_population)=var_name ## 对数据量的列名重新命名
for (a in file) { ## 对file向量里的每个文件进行逐一读取
  data <- fread(a) %>% as.data.frame() %>% selASCVDt(var_name) %>% ## 获取需要的var_name下的变量 
    filter(age_group_name %in% ages_2 & location_id !=533) ## 获取年龄为age_2向量下的年龄组，并去除location_id=533的地区
  GBD_population <- rbind(GBD_population,data)
}
### 对性别label进行重命名：GBD疾病数据性别首字母大写，人口数据首字母为小写
GBD_population <- GBD_population %>% mutate(sex_name = case_when(
  sex_name == "both"  ~ "Both",
  sex_name == "male"  ~ "Male",
  sex_name == "female" ~ "Female")) %>% 
  selASCVDt(-1)
head(GBD_population)


#### 读取预测人口数据
prediction_var_name <- c("location_name","sex","year_id","age_group_name","val") ### 对列名重新命名
GBD_population_prediction <- fread('IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv') %>% as.data.frame() %>% 
  selASCVDt(prediction_var_name) %>%
  filter(year_id %in% 2020:2030)
### 对变量重命名，该数据集里的sex对应人口学数据中的sex_name，为合并需要，需要将两者数据变量名统一
names(GBD_population_prediction) <- var_name[-1]

unique(GBD_population_prediction$age_group_name)

# 由于预测人口数据没有<1的年龄数据，因此我们需要进行转换，将Early Neonatal,Late Neonatal, Post Neonatal,合并成<1的年龄数据
### 筛选`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据并根据location_name,sex_name,year_id 进行分组后对3个年龄的val值相加得到<1 year的人口学数据
GBD_1year <- GBD_population_prediction %>% 
  filter(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal")) %>%
  group_by(location_name,sex_name,year_id) %>% 
  summarise(val=sum(val)) %>%
  mutate(age_group_name="<1 year") %>% 
  selASCVDt(var_name[-1])
## 再将 "Early Neonatal","Late Neonatal", "Post Neonatal"数据去除，加上<1 year的人口学数据
GBD_population_prediction <- GBD_population_prediction %>% filter(!(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal"))) %>%
  rbind(GBD_1year)
unique(GBD_population_prediction$age_group_name)

# 人口数据和预测人口数据进行合并
##### 合并现人口数+预测人口数
GBD <- rbind(GBD_population,GBD_population_prediction)
unique(GBD$age_group_name)

#### 计算0-4岁的人口学数据
GBD_age4 <- GBD %>% filter(age_group_name %in% c("<1 year","1 to 4")) %>%
  group_by(location_name,sex_name,year_id) %>%
  summarize(val=sum(val)) %>%  mutate(age_group_name='0 to 4') %>%
  selASCVDt(var_name[-1])
GBD <- rbind(GBD,GBD_age4)  ### 合并计算好的“0 to 4”的数据
## 获取GBD里age_3下的年龄组数据，并进行重新排序
GBD <- subset(GBD, age_group_name %in% ages_3) %>%
  mutate(age_group_name=factor(age_group_name,levels=ages_3,ordered = T)) %>%
  arrange(age_group_name)

unique(GBD$age_group_name)

## 提取对应国家的人口学数据
##  提取对应国家的人口学数据
GBD_Global_Male <- GBD %>% filter(location_name=='Global' & sex_name == 'Male')
GBD_Global_Female <-  GBD %>% filter(location_name=='Global' & sex_name == 'Female')

GBD_Global_Male_n <- reshape2::dcast(data = GBD_Global_Male, 
                                     year_id~ age_group_name,
                                     value.var = c("val")) %>% 
                                     selASCVDt(-1) 
GBD_Global_Female_n <- reshape2::dcast(data = GBD_Global_Female, 
                                       year_id ~ age_group_name,
                                       value.var = c("val")) %>% 
                                       selASCVDt(-1)

GBD_Global_Both_n <- GBD_Global_Female_n + GBD_Global_Male_n 

## 建立ASCVD_pro数据集，用'NA'进行填充，并将行、列名进行重新命名成一样的名字，方便后面的合并
ASCVD_pro <- matrix(data = NA, nrow = 2030-2021, ncol = ncol(GBD_Global_Male_n)) %>% as.data.frame()
rownames(ASCVD_pro) <- seq(2020,2030,1)
colnames(ASCVD_pro) <-  names(ASCVD_Male_incidence_n)

ASCVD_Male_incidence_n  <- rbind(ASCVD_Male_incidence_n , ASCVD_pro)
ASCVD_Female_incidence_n  <- rbind(ASCVD_Female_incidence_n , ASCVD_pro)

###
Male_esoph <- APCList(ASCVD_Male_incidence_n, GBD_Global_Male_n, gf = 5)
Male_bapc_result <- BAPC(Male_esoph, predict = list(npredict = 11, retro = T),
                         sASCVDondDiff = FALSE, stdweight = wstand, verbose = F)

Female_esoph <- APCList(ASCVD_Female_incidence_n, GBD_Global_Female_n, gf = 5)
Female_bapc_result <- BAPC(Female_esoph, predict = list(npredict = 11, retro = T),
                           sASCVDondDiff = FALSE, stdweight = wstand, verbose = F)

## 由于“0 to 4”，“5 to 9”，“10 to 14”，“15 to 19”里的数据结果本来是空的，但是我们的预测结果里是
## 有数值的，甚至有负值，不同于Norpred可以手动规定模型是从哪一个年龄组开始预测，我们需要手动转换成0
### 将预测的不同年龄组发病率结果里4个年龄组换成0
Male_bapc_result@agespASCVD.rate[["0 to 4"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.rate[["0 to 4"]]) <- c('mean','sd')
Male_bapc_result@agespASCVD.rate[["5 to 9"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.rate[["5 to 9"]]) <- c('mean','sd')
Male_bapc_result@agespASCVD.rate[["10 to 14"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.rate[["10 to 14"]]) <- c('mean','sd')
Male_bapc_result@agespASCVD.rate[["15 to 19"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.rate[["15 to 19"]]) <- c('mean','sd')
### 将预测的不同年龄组发病数结果里4个年龄组换成0
Male_bapc_result@agespASCVD.proj[["0 to 4"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.proj[["0 to 4"]]) <- c('mean','sd')
Male_bapc_result@agespASCVD.proj[["5 to 9"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.proj[["5 to 9"]]) <- c('mean','sd')
Male_bapc_result@agespASCVD.proj[["10 to 14"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.proj[["10 to 14"]]) <- c('mean','sd')
Male_bapc_result@agespASCVD.proj[["15 to 19"]] <- matrix(0,nrow=2030-1989,ncol=2) %>% as.data.frame()
names(Male_bapc_result@agespASCVD.proj[["15 to 19"]]) <- c('mean','sd')

## 不同年龄段的发病数——agespASCVD.proj函数
## 男性
Male_proj <- agespASCVD.proj(x = Male_bapc_result) %>% as.data.frame()
head(Male_proj)

## “%like%”是data.table中的一个函数，可以匹配一定形式的词语
## 预测值为表格中含“mean”的变量，因此我们用 %like% 取变量名中含有'mean'的变量
Male_proj_mean <- Male_proj[,colnames(Male_proj) %like% 'mean']
names(Male_proj_mean) <- ages_3
## 女性
Female_proj <- agespASCVD.proj(x = Female_bapc_result) %>% as.data.frame()   ### 
Female_proj_mean <- Female_proj[,colnames(Female_proj) %like% 'mean']
names(Female_proj_mean) <- ages_3

Both_proj_mean <- Female_proj_mean+ Male_proj_mean

head(Male_proj_mean)

## 不同年龄段的发病率——agespASCVD.rate函数
Male_rate <- agespASCVD.rate(x = Male_bapc_result) %>% as.data.frame()
head(Male_rate)
Male_rate_mean <- Male_rate[,colnames(Male_rate) %like% 'mean']*100000
colnames(Male_rate_mean) <- ages_3
Male_rate_mean[,1:4] <- 0 ## ### 使得前面手动添加的空数据的年龄组发病重新赋值为0，预测的不准确

Female_rate <- agespASCVD.rate(x = Female_bapc_result) %>% as.data.frame()
Female_rate_mean <- Female_rate[,colnames(Female_rate) %like% 'mean']*100000
colnames(Female_rate_mean) <- ages_3
Female_rate_mean[,1:4] <- 0 ## ### 使得前面手动添加的空数据的年龄组发病重新赋值为0，预测的不准确

Both_rate_mean <- Both_proj_mean/GBD_Global_Both_n*100000

head(Male_rate_mean)
head(Both_rate_mean)

## 标准发病率——agestd.rate函数
Male_ASR <- agestd.rate(x = Male_bapc_result) %>% as.data.frame()
Male_ASR$mean <- Male_ASR$mean*100000
Male_ASR$year <- rownames(Male_ASR)

Female_ASR <- agestd.rate(x =Female_bapc_result) %>% as.data.frame()
Female_ASR$mean <- Female_ASR$mean*100000
Female_ASR$year <- rownames(Female_ASR)


year_index <- 1990:2030
Both_ASR <- matrix(nrow = 0, ncol = 2) %>% as.data.frame()
names(Both_ASR) <- c("crude.rate","adj.rate")
#循环语句的目的是为了通过ageadjust.dirASCVDt计算每一年的标准发病率
for (i in 1:(2030-1989)) {
  asr = ageadjust.dirASCVDt(count = Both_proj_mean[i,], pop = GBD_Global_Both_n[i,],
                         stdpop = wstand)
  Both_ASR[i,1:2] <- round(asr[1:2]*10^5,2)
}
Both_ASR$year <- 1990:2030

## 总发病人数，apply(Male_proj_mean, 1, sum)对按行进行sum
Male_sum_year <- apply(Male_proj_mean, 1, sum) %>% as.data.frame()
colnames(Male_sum_year) <- 'number'
Male_sum_year$year <- rownames(Male_sum_year)


Female_sum_year <- apply(Female_proj_mean, 1, sum) %>% as.data.frame()
colnames(Female_sum_year) <- 'number'
Female_sum_year$year <- rownames(Female_sum_year)

Male_sum_year <- apply(Male_sum_year, 2, as.numeric) %>% as.data.frame()
Female_sum_year <- apply(Female_sum_year, 2, as.numeric) %>% as.data.frame()
Both_proj_mean <- Female_proj_mean + Male_proj_mean
Both_sum_year <- Male_sum_year + Female_sum_year
Both_sum_year$year <- 1990:2030


plotBAPC(Male_bapc_result, scale=10^5, type = 'ageStdRate',showdata = T,
         col.fan =terrain.colors)


plotBAPC(Male_bapc_result, scale=10^5, type = 'ageSpASCVDRate',showdata = T,
         col.fan =terrain.colors)


## 用到qapc函数将0.025以及0.975写入到BAPC结果中
Male_bapc_result <- qapc(Male_bapc_result,percentiles=c(0.025,0.975))
Female_bapc_result <- qapc(Female_bapc_result,percentiles=c(0.025,0.975))

## 获取ASR以及95%CrI
Male_ASR <- agestd.rate(x = Male_bapc_result) %>% as.data.frame()*10^5
Female_ASR <- agestd.rate(x = Female_bapc_result) %>% as.data.frame()*10^5
Male_ASR$year <- 1990:2030
Female_ASR$year <- 1990:2030

head(Male_ASR)

## 获取标准化发病数及95%CrI
Male_Aproj <- agestd.proj(x = Male_bapc_result) %>% as.data.frame()
Female_Aproj <- agestd.proj(x = Female_bapc_result) %>% as.data.frame()
Male_Aproj$year <- 1990:2030
Female_Aproj$year <- 1990:2030
head(Male_Aproj)

## 建立3个空的数据集，目的是为了提取各个年龄组的发病数和95%CrI
## 以男性数据为例
Male_proj_mean <- matrix(NA,nrow= 2030-1989, ncol=length(ages_3)) %>% as.data.frame()
Male_proj_low <- matrix(NA,nrow= 2030-1989, ncol=length(ages_3)) %>% as.data.frame()
Male_proj_up <- matrix(NA,nrow= 2030-1989, ncol=length(ages_3)) %>% as.data.frame()
### 建立循环语句，循环length(ages_3)次，依次将每个年龄组的数据的mean,95%CrI的上下限
for (i in 1:length(ages_3)) {
  Male_proj_mean[,i] <- agespASCVD.proj(Male_bapc_result)[[i]][,1]
  Male_proj_low[,i] <- agespASCVD.proj(Male_bapc_result)[[i]][,3]
  Male_proj_up[,i] <- agespASCVD.proj(Male_bapc_result)[[i]][,4]
}

names(Male_proj_mean) <- ages_3
rownames(Male_proj_mean) <- 1990:2030
names(Male_proj_up) <- ages_3
rownames(Male_proj_up) <- 1990:2030
names(Male_proj_low) <- ages_3
rownames(Male_proj_low) <- 1990:2030

head(Male_proj_mean)

## 建立3个空的数据集，目的是为了提取各个年龄组的发病率和95%CrI
## 以男性数据为例
Male_rate_mean <- matrix(NA,nrow= 2030-1989, ncol=length(ages_3)) %>% as.data.frame()
Male_rate_low <- matrix(NA,nrow= 2030-1989, ncol=length(ages_3)) %>% as.data.frame()
Male_rate_up <- matrix(NA,nrow= 2030-1989, ncol=length(ages_3)) %>% as.data.frame()
### 建立循环语句，循环length(ages_3)次，依次将每个年龄组的数据的mean,95%CrI的上下限
for (i in 1:length(ages_3)) {
  Male_rate_mean[,i] <- agespASCVD.rate(Male_bapc_result)[[i]][,1]*10^5
  Male_rate_up[,i] <- agespASCVD.rate(Male_bapc_result)[[i]][,3]*10^5
  Male_rate_low[,i] <- agespASCVD.rate(Male_bapc_result)[[i]][,4]*10^5
}

names(Male_rate_mean) <- ages_3
rownames(Male_rate_mean) <- 1990:2030
names(Male_rate_up) <- ages_3
rownames(Male_rate_up) <- 1990:2030
names(Male_rate_low) <- ages_3
rownames(Male_rate_low) <- 1990:2030

head(Male_rate_mean)

###
Female_ASR$sex <- 'Female'
Male_ASR$sex <- 'Male'

Male_Aproj$sex <- 'Male'
Female_Aproj$sex <- 'Female'

ASR <- rbind(Female_ASR,Male_ASR)
Num <- rbind(Male_Aproj,Female_Aproj)


ratio <-max(ASR$mean)/max(Num$mean)

plot <- ggplot(Num,aes(year,mean))+
  geom_col(aes(fill=sex),position = 'dodge',width = 0.8)+
  geom_errorbar(aes(year,group=sex,ymin=`0.025Q`,ymax=`0.975Q`),
                position = position_dodge(width = 0.8),
                width=0.7,cex=0.5)+
  labs(title = NULL,x='Year',y='Number of age-standardized cases') +
  theme_bw() +
  theme(plot.title=element_text(hjust=0.5),
        axis.text.x=element_text(vjust=1,size=8,color='black'),
        axis.text.y=element_text(size=8,color='black'),
        axis.title.y = element_text(size = 10),
        axis.title.x = element_text(size = 10),
        title = element_text(size = 10, hjust = 0.5),
        legend.position = 'right') +
  geom_ribbon(data=ASR,
              aes(x=year,ymin=`0.025Q`/ratio,ymax=`0.975Q`/ratio,
                  fill=sex),
              alpha=0.6)+
  geom_line(data=ASR,
            aes(x=year,y=mean/ratio,
                color=sex)) + 
  scale_y_continuous(sASCVD.axis = sASCVD_axis(~.*ratio,
                                         name="ASR (per 100000 populations)"))
plot
