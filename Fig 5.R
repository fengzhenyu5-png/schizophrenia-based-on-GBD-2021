
setwd("D:/课程材料/代码及实操/实操/10 BAPC")
#包的安装
install.packages("remotes")
install.packages("foreach")
##### 下载后安装nordpred、INLA包，在本地安装
install.packages("haraldwf-nordpred-ef83b2c.tar.gz", repos = NULL, type = "source")
install.packages("INLA", repos = "https://inla.r-inla-download.org/R/stable", dependencies = TRUE)


install.packages("cmprsk")
install.packages("fanplot")
install.packages("Epi")
install.packages("caTools")
install.packages("BAPC", repos="http://R-Forge.R-project.org")
install.packages("sp")
install.packages("Matrix")
install.packages("fmesher")

library(remotes)
library(foreach)
library(cmprsk)
library(fanplot)
library(Epi)
library(caTools)
library(BAPC)
library(openxlsx)
library(INLA)
library(nordpred)
library(reshape)
library(data.table)
library(tidyr)
library(tidyverse)
library(epitools)
library(ggplot2)
source("function_year5.R")
library(dplyr)
library(grid)
library(magick)

#inla.upgrade() # for the stable version


### 男性发病率BAPC

# 1990-2019年人口学数据

# 发病数据需要的年龄分层
age1 <- c("<5 years","5-9 years","10-14 years","15-19 years","20-24 years",
          "25-29 years","30-34 years","35-39 years","40-44 years","45-49 years",
          "50-54 years","55-59 years","60-64 years","65-69 years","70-74 years",
          "75-79 years","80-84 years","85-89 years","90-94 years","95+ years")   ###20个年龄组



#### 调取标准人口百分比用
ages_2 <- c("<1 year","1 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
            "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59",
            "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", "85 to 89",
            "90 to 94", "95 plus")

####  预测的年龄结构
ages_3 <- c("0 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
            "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59",
            "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", "85 to 89",
            "90 to 94", "95 plus")


# 标准年龄结构数据age_stand
age_stand <- read.csv("age_stand.csv")
#标准构成比
wstand <- c(age_stand$std_population[1:2] %>% as.numeric() %>% sum(),
            age_stand$std_population[3:21] %>% as.numeric())/sum(age_stand$std_population[1:21])
wstand
sum(wstand)





IBD_Global <- read.csv('IBD_Global.csv')
########Both#######
####Incidence####
#####先处理发生人数数据#####
IBD_in_Male<- subset(IBD_Global,
                     (IBD_Global$age_name %in% age1 ) &
                       IBD_Global$sex_name=="Male"&
                       IBD_Global$location_name=='Global'&
                       IBD_Global$metric_name== 'Number' &
                       IBD_Global$measure_name=='Incidence') #这些指标可以改

unique(IBD_in_Male$age_name)
IBD_in_Male$age_name<-gsub(" years","",IBD_in_Male$age_name)
IBD_in_Male$age_name <- factor(IBD_in_Male$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                "90-94", "95+"))

# 提取数据Measure_name,age_name,year,val
IBD_in_Male <- IBD_in_Male[,c("measure_name", "age_name","year","val")]

#长转宽
IBD_in_Male_n <- reshape2::dcast(data=IBD_in_Male, year ~ age_name, value.var="val")
rownames(IBD_in_Male_n) <- IBD_in_Male_n$year
IBD_in_Male_n <- IBD_in_Male_n[,-1]


#IBD_in_Male_n <- apply(IBD_in_Male_n,c(1,2),as.integer) %>% as.data.frame
####含义####
IBD_in_Male_n <- apply(IBD_in_Male_n,c(1,2),round) %>% as.data.frame



####人口数据#####
###人口数据

var_name <- c("location_name", "sex_name", "year", "age_name", "val") 
GBD_population  <-  data.frame()
#names(GBD_population) = var_name
path = "C:\\Users\\fengz\\Desktop\\精神分裂症GBD\\GBD_population"
fileName = dir(path)
fileName
GBD_population <- data.frame()

#population<-data.frame()
for(k in 1:length(fileName)){
  data = read.csv(file = paste(path,fileName[k],sep = "\\"),
                  header = T,stringsAsFactors = F)
  GBD_population=rbind(GBD_population,data)
}
GBD_population<-GBD_population%>% dplyr::select(var_name) %>% 
  filter(location_name %in% 'Global' & age_name %in% age1 )

# write.csv(GBD_population,file = "GBD_population.csv")
# GBD_population<-read.csv("GBD_population.csv")
GBD_population$age_name<-gsub(" years","",GBD_population$age_name)

#GBD_population <- GBD_population[!duplicated(GBD_population),]
#GBD_Both_population<- subset(GBD_population,GBD_population$sex_name =="Both")
#GBD_Female_population<- subset(GBD_population,GBD_population$sex_name =="Female")
GBD_Male_population<- subset(GBD_population,GBD_population$sex_name =="Male")



 ###### 2020-2030年人口学数据#####
prediction_var_name <- c("location_name", "sex", "year_id", "age_group_name", "val")
GBD_Male_population_prediction <- fread("IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv") %>%
  dplyr::select(prediction_var_name) %>%
  dplyr::filter(location_name %in% 'Global' & year_id %in% 2022:2036
                & sex %in% "Male")
unique(GBD_Male_population_prediction$age_group_name)

## 由于预测人口数据没有<1的年龄数据，因此我们需要进行转换，将Early Neonatal,Late Neonatal, Post Neonatal,合并成<1的年龄数据
## 筛选`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据并根据location_name,sex,year_id 进行分组后对3个年龄的val值相加得到<1 year的人口学数据
## 同时加上1-4岁的数据，组成<5岁的人口数据
GBD_5year <- GBD_Male_population_prediction %>% 
  filter(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4")) %>%
  group_by(location_name,sex,year_id) %>% 
  summarise(val=sum(val)) %>%
  mutate(age_group_name="<5")

## 再将 "Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4"数据去除,加上<5 year的人口学数据
GBD_Male_population_prediction <- GBD_Male_population_prediction %>% filter(!(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","All Ages","1 to 4"))) %>%
  rbind(GBD_5year)

names(GBD_Male_population_prediction)[names(GBD_Male_population_prediction) == 'age_group_name'] <- 'age_name'

GBD_Male_population_prediction$age_name<-gsub(" to ","-",GBD_Male_population_prediction$age_name)
GBD_Male_population_prediction$age_name<-gsub(" plus","+",GBD_Male_population_prediction$age_name)

unique(GBD_Male_population_prediction$age_name)
unique(IBD_in_Male$age_name)

colnames(GBD_Male_population_prediction)<-var_name
#####合并人口学数据1990-2036#####
GBD <- rbind(GBD_Male_population, GBD_Male_population_prediction)
GBD$age_name<-factor(GBD$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                              "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                              "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                              "90-94", "95+"))
unique(GBD$age_name)





# 整理人口学数据变成BAPC能够识别的数据形式

GBD_Global_Male <- subset(GBD,location_name=="Global" & sex_name=="Male")
GBD_Global_Male$age_name<-factor(GBD_Global_Male$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                 "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                 "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                 "90-94", "95+"))
GBD_Global_Male_n <- dcast(data=GBD_Global_Male, year~age_name, value.var=c("val")) %>% as.data.frame()

#改行名
rownames(GBD_Global_Male_n) <- GBD_Global_Male_n$year

GBD_Global_Male_n <- GBD_Global_Male_n[,-1]

GBD_Global_Male_n <- apply(GBD_Global_Male_n, c(1,2), as.numeric) %>% as.data.frame()
GBD_Global_Male_n <- apply(GBD_Global_Male_n, c(1,2), round) %>% as.data.frame()



# 补充没有发病人数数据的年份
IBD_pro <- matrix(data=NA, nrow=2036-2021, ncol=ncol(GBD_Global_Male_n)) %>% as.data.frame()
rownames(IBD_pro) <- seq(2022, 2036, 1)
colnames(IBD_pro) <- names(IBD_in_Male_n)

IBD_pro_n <- rbind(IBD_in_Male_n, IBD_pro)
IBD_pro_n <- apply(IBD_pro_n, c(1,2), as.numeric) %>% as.data.frame()
IBD_pro_n <- apply(IBD_pro_n, c(1,2), round) %>% as.data.frame()

require(INLA)
#sum(wstand)
# 模型预测
Schizophrenia_Male_input <- APCList(IBD_pro_n, GBD_Global_Male_n, gf=5)##gf为年份间隔
Schizophrenia_Male_bapc_result <- BAPC(Schizophrenia_Male_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)

par(ann=FALSE)
par(mar = c(2.5, 4, 2, 2) )
p1<-plotBAPC(Schizophrenia_Male_bapc_result, 
                     scale=10^5, 
                     type = 'ageStdRate', 
                     showdata = TRUE)
title(main = "ASIR of Male ",xlab = "Year", ylab = "ASIR (per 100 000)")
grid.text("B", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p1 <- recordPlot()
replayPlot(p1)


#提取数据
Male_de =data.frame(Schizophrenia_Male_bapc_result@agestd.rate)


fs=data.frame(Schizophrenia_Male_input@pyrs)





###女性发病率BAPC

# 标准年龄结构数据age_stand
age_stand <- read.csv("age_stand.csv")
#标准构成比
wstand <- c(age_stand$std_population[1:2] %>% as.numeric() %>% sum(),
            age_stand$std_population[3:21] %>% as.numeric())/sum(age_stand$std_population[1:21])
wstand
sum(wstand)





IBD_Global <- read.csv('IBD_Global.csv')
########Both#######
#####先处理发生人数数据#####
IBD_in_Female<- subset(IBD_Global,
                     (IBD_Global$age_name %in% age1 ) &
                       IBD_Global$sex_name=="Female"&
                       IBD_Global$location_name=='Global'&
                       IBD_Global$metric_name== 'Number' &
                       IBD_Global$measure_name=='Incidence') #这些指标可以改

unique(IBD_in_Female$age_name)
IBD_in_Female$age_name<-gsub(" years","",IBD_in_Female$age_name)
IBD_in_Female$age_name <- factor(IBD_in_Female$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                "90-94", "95+"))

# 提取数据Measure_name,age_name,year,val
IBD_in_Female <- IBD_in_Female[,c("measure_name", "age_name","year","val")]

#长转宽
IBD_in_Female_n <- reshape2::dcast(data=IBD_in_Female, year ~ age_name, value.var="val")
rownames(IBD_in_Female_n) <- IBD_in_Female_n$year
IBD_in_Female_n <- IBD_in_Female_n[,-1]


#IBD_in_Female_n <- apply(IBD_in_Female_n,c(1,2),as.integer) %>% as.data.frame
####含义####
IBD_in_Female_n <- apply(IBD_in_Female_n,c(1,2),round) %>% as.data.frame



####人口数据#####
###人口数据

# write.csv(GBD_population,file = "GBD_population.csv")
# GBD_population<-read.csv("GBD_population.csv")
GBD_population$age_name<-gsub(" years","",GBD_population$age_name)

#GBD_population <- GBD_population[!duplicated(GBD_population),]
#GBD_Both_population<- subset(GBD_population,GBD_population$sex_name =="Both")
GBD_Female_population<- subset(GBD_population,GBD_population$sex_name =="Female")
#GBD_Male_population<- subset(GBD_population,GBD_population$sex_name =="Male")



###### 2020-2030年人口学数据#####
prediction_var_name <- c("location_name", "sex", "year_id", "age_group_name", "val")
GBD_Female_population_prediction <- fread("IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv") %>%
  dplyr::select(prediction_var_name) %>%
  dplyr::filter(location_name %in% 'Global' & year_id %in% 2022:2036
                & sex %in% "Female")
unique(GBD_Female_population_prediction$age_group_name)

## 由于预测人口数据没有<1的年龄数据，因此我们需要进行转换，将Early Neonatal,Late Neonatal, Post Neonatal,合并成<1的年龄数据
## 筛选`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据并根据location_name,sex,year_id 进行分组后对3个年龄的val值相加得到<1 year的人口学数据
## 同时加上1-4岁的数据，组成<5岁的人口数据
GBD_Female_5year <- GBD_Female_population_prediction %>% 
  filter(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4")) %>%
  group_by(location_name,sex,year_id) %>% 
  summarise(val=sum(val)) %>%
  mutate(age_group_name="<5")

## 再将 "Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4"数据去除,加上<5 year的人口学数据
GBD_Female_population_prediction <- GBD_Female_population_prediction %>% filter(!(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","All Ages","1 to 4"))) %>%
  rbind(GBD_Female_5year)

names(GBD_Female_population_prediction)[names(GBD_Female_population_prediction) == 'age_group_name'] <- 'age_name'

GBD_Female_population_prediction$age_name<-gsub(" to ","-",GBD_Female_population_prediction$age_name)
GBD_Female_population_prediction$age_name<-gsub(" plus","+",GBD_Female_population_prediction$age_name)

unique(GBD_Female_population_prediction$age_name)
unique(IBD_in_Female$age_name)

colnames(GBD_Female_population_prediction)<-var_name
#####合并人口学数据1990-2036#####
GBD <- rbind(GBD_Female_population, GBD_Female_population_prediction)
GBD$age_name<-factor(GBD$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                              "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                              "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                              "90-94", "95+"))
unique(GBD$age_name)





# 整理人口学数据变成BAPC能够识别的数据形式

GBD_Global_Female <- subset(GBD,location_name=="Global" & sex_name=="Female")
GBD_Global_Female$age_name<-factor(GBD_Global_Female$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                      "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                      "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                      "90-94", "95+"))
GBD_Global_Female_n <- dcast(data=GBD_Global_Female, year~age_name, value.var=c("val")) %>% as.data.frame()

#改行名
rownames(GBD_Global_Female_n) <- GBD_Global_Female_n$year

GBD_Global_Female_n <- GBD_Global_Female_n[,-1]

GBD_Global_Female_n <- apply(GBD_Global_Female_n, c(1,2), as.numeric) %>% as.data.frame()
GBD_Global_Female_n <- apply(GBD_Global_Female_n, c(1,2), round) %>% as.data.frame()



# 补充没有发病人数数据的年份
IBD_pro2 <- matrix(data=NA, nrow=2036-2021, ncol=ncol(GBD_Global_Female_n)) %>% as.data.frame()
rownames(IBD_pro2) <- seq(2022, 2036, 1)
colnames(IBD_pro2) <- names(IBD_in_Female_n)

IBD_pro2_n <- rbind(IBD_in_Female_n, IBD_pro2)
IBD_pro2_n <- apply(IBD_pro2_n, c(1,2), as.numeric) %>% as.data.frame()
IBD_pro2_n <- apply(IBD_pro2_n, c(1,2), round) %>% as.data.frame()

require(INLA)
#sum(wstand)
# 模型预测
Schizophrenia_Female_input <- APCList(IBD_pro2_n, GBD_Global_Female_n, gf=5)##gf为年份间隔
Schizophrenia_Female_bapc_result <- BAPC(Schizophrenia_Female_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)

par(ann=FALSE)
par(mar = c(2.5, 4, 2, 2) )
p2<-plotBAPC(Schizophrenia_Female_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASIR of Female ",xlab = "Year", ylab = "ASIR (per 100 000)")
grid.text("C", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p2 <- recordPlot()
replayPlot(p2)



#提取数据
Female_de =data.frame(Schizophrenia_Female_bapc_result@agestd.rate)
fd =data.frame(Schizophrenia_Female_bapc_result@pyrs)


###全体人口

GBD_Global_Both_n <- GBD_Global_Female_n + GBD_Global_Male_n

IBD_pro3_n <- IBD_pro_n + IBD_pro2_n

Schizophrenia_Both_input <- APCList(IBD_pro3_n, GBD_Global_Both_n, gf=5)##gf为年份间隔
Schizophrenia_Both_bapc_result <- BAPC(Schizophrenia_Both_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)


par(ann=FALSE)
par(mar = c(2.5, 4, 2, 2) )
p3<-plotBAPC(Schizophrenia_Both_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASIR of Both ",xlab = "Year", ylab = "ASIR (per 100 000)")
grid.text("A", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p3 <- recordPlot()
replayPlot(p3)


#######画图

####Prevalence####
#####先处理发生人数数据#####
IBD_in_Male<- subset(IBD_Global,
                     (IBD_Global$age_name %in% age1 ) &
                       IBD_Global$sex_name=="Male"&
                       IBD_Global$location_name=='Global'&
                       IBD_Global$metric_name== 'Number' &
                       IBD_Global$measure_name=='Prevalence') #这些指标可以改

unique(IBD_in_Male$age_name)
IBD_in_Male$age_name<-gsub(" years","",IBD_in_Male$age_name)
IBD_in_Male$age_name <- factor(IBD_in_Male$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                "90-94", "95+"))

# 提取数据Measure_name,age_name,year,val
IBD_in_Male <- IBD_in_Male[,c("measure_name", "age_name","year","val")]

#长转宽
IBD_in_Male_n <- reshape2::dcast(data=IBD_in_Male, year ~ age_name, value.var="val")
rownames(IBD_in_Male_n) <- IBD_in_Male_n$year
IBD_in_Male_n <- IBD_in_Male_n[,-1]


#IBD_in_Male_n <- apply(IBD_in_Male_n,c(1,2),as.integer) %>% as.data.frame
####含义####
IBD_in_Male_n <- apply(IBD_in_Male_n,c(1,2),round) %>% as.data.frame



####人口数据#####
###人口数据

var_name <- c("location_name", "sex_name", "year", "age_name", "val") 
GBD_population  <-  data.frame()
#names(GBD_population) = var_name
path = "C:\\Users\\fengz\\Desktop\\精神分裂症GBD\\GBD_population"
fileName = dir(path)
fileName
GBD_population <- data.frame()

#population<-data.frame()
for(k in 1:length(fileName)){
  data = read.csv(file = paste(path,fileName[k],sep = "\\"),
                  header = T,stringsAsFactors = F)
  GBD_population=rbind(GBD_population,data)
}
GBD_population<-GBD_population%>% dplyr::select(var_name) %>% 
  filter(location_name %in% 'Global' & age_name %in% age1 )

# write.csv(GBD_population,file = "GBD_population.csv")
# GBD_population<-read.csv("GBD_population.csv")
GBD_population$age_name<-gsub(" years","",GBD_population$age_name)

#GBD_population <- GBD_population[!duplicated(GBD_population),]
#GBD_Both_population<- subset(GBD_population,GBD_population$sex_name =="Both")
#GBD_Female_population<- subset(GBD_population,GBD_population$sex_name =="Female")
GBD_Male_population<- subset(GBD_population,GBD_population$sex_name =="Male")



###### 2020-2030年人口学数据#####
prediction_var_name <- c("location_name", "sex", "year_id", "age_group_name", "val")
GBD_Male_population_prediction <- fread("IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv") %>%
  dplyr::select(prediction_var_name) %>%
  dplyr::filter(location_name %in% 'Global' & year_id %in% 2022:2036
                & sex %in% "Male")
unique(GBD_Male_population_prediction$age_group_name)

## 由于预测人口数据没有<1的年龄数据，因此我们需要进行转换，将Early Neonatal,Late Neonatal, Post Neonatal,合并成<1的年龄数据
## 筛选`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据并根据location_name,sex,year_id 进行分组后对3个年龄的val值相加得到<1 year的人口学数据
## 同时加上1-4岁的数据，组成<5岁的人口数据
GBD_5year <- GBD_Male_population_prediction %>% 
  filter(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4")) %>%
  group_by(location_name,sex,year_id) %>% 
  summarise(val=sum(val)) %>%
  mutate(age_group_name="<5")

## 再将 "Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4"数据去除,加上<5 year的人口学数据
GBD_Male_population_prediction <- GBD_Male_population_prediction %>% filter(!(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","All Ages","1 to 4"))) %>%
  rbind(GBD_5year)

names(GBD_Male_population_prediction)[names(GBD_Male_population_prediction) == 'age_group_name'] <- 'age_name'

GBD_Male_population_prediction$age_name<-gsub(" to ","-",GBD_Male_population_prediction$age_name)
GBD_Male_population_prediction$age_name<-gsub(" plus","+",GBD_Male_population_prediction$age_name)

unique(GBD_Male_population_prediction$age_name)
unique(IBD_in_Male$age_name)

colnames(GBD_Male_population_prediction)<-var_name
#####合并人口学数据1990-2036#####
GBD <- rbind(GBD_Male_population, GBD_Male_population_prediction)
GBD$age_name<-factor(GBD$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                              "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                              "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                              "90-94", "95+"))
unique(GBD$age_name)





# 整理人口学数据变成BAPC能够识别的数据形式

GBD_Global_Male <- subset(GBD,location_name=="Global" & sex_name=="Male")
GBD_Global_Male$age_name<-factor(GBD_Global_Male$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                      "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                      "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                      "90-94", "95+"))
GBD_Global_Male_n <- dcast(data=GBD_Global_Male, year~age_name, value.var=c("val")) %>% as.data.frame()

#改行名
rownames(GBD_Global_Male_n) <- GBD_Global_Male_n$year

GBD_Global_Male_n <- GBD_Global_Male_n[,-1]

GBD_Global_Male_n <- apply(GBD_Global_Male_n, c(1,2), as.numeric) %>% as.data.frame()
GBD_Global_Male_n <- apply(GBD_Global_Male_n, c(1,2), round) %>% as.data.frame()



# 补充没有发病人数数据的年份
IBD_pro <- matrix(data=NA, nrow=2036-2021, ncol=ncol(GBD_Global_Male_n)) %>% as.data.frame()
rownames(IBD_pro) <- seq(2022, 2036, 1)
colnames(IBD_pro) <- names(IBD_in_Male_n)

IBD_pro_n <- rbind(IBD_in_Male_n, IBD_pro)
IBD_pro_n <- apply(IBD_pro_n, c(1,2), as.numeric) %>% as.data.frame()
IBD_pro_n <- apply(IBD_pro_n, c(1,2), round) %>% as.data.frame()

require(INLA)
#sum(wstand)
# 模型预测
Schizophrenia_Male_input <- APCList(IBD_pro_n, GBD_Global_Male_n, gf=5)##gf为年份间隔
Schizophrenia_Male_bapc_result <- BAPC(Schizophrenia_Male_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)

par(ann=FALSE)
par(mar = c(2.5, 4, 2, 2) )
p4<-plotBAPC(Schizophrenia_Male_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASPR of Male ",xlab = "Year", ylab = "ASPR (per 100 000)")
grid.text("E", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p4 <- recordPlot()
replayPlot(p4)




#提取数据
Male_de =data.frame(Schizophrenia_Male_bapc_result@agestd.rate)


fs=data.frame(Schizophrenia_Male_input@pyrs)





###女性发病率BAPC

# 标准年龄结构数据age_stand
age_stand <- read.csv("age_stand.csv")
#标准构成比
wstand <- c(age_stand$std_population[1:2] %>% as.numeric() %>% sum(),
            age_stand$std_population[3:21] %>% as.numeric())/sum(age_stand$std_population[1:21])
wstand
sum(wstand)





IBD_Global <- read.csv('IBD_Global.csv')
########Both#######
#####先处理发生人数数据#####
IBD_in_Female<- subset(IBD_Global,
                       (IBD_Global$age_name %in% age1 ) &
                         IBD_Global$sex_name=="Female"&
                         IBD_Global$location_name=='Global'&
                         IBD_Global$metric_name== 'Number' &
                         IBD_Global$measure_name=='Prevalence') #这些指标可以改

unique(IBD_in_Female$age_name)
IBD_in_Female$age_name<-gsub(" years","",IBD_in_Female$age_name)
IBD_in_Female$age_name <- factor(IBD_in_Female$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                    "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                    "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                    "90-94", "95+"))

# 提取数据Measure_name,age_name,year,val
IBD_in_Female <- IBD_in_Female[,c("measure_name", "age_name","year","val")]

#长转宽
IBD_in_Female_n <- reshape2::dcast(data=IBD_in_Female, year ~ age_name, value.var="val")
rownames(IBD_in_Female_n) <- IBD_in_Female_n$year
IBD_in_Female_n <- IBD_in_Female_n[,-1]


#IBD_in_Female_n <- apply(IBD_in_Female_n,c(1,2),as.integer) %>% as.data.frame
####含义####
IBD_in_Female_n <- apply(IBD_in_Female_n,c(1,2),round) %>% as.data.frame



####人口数据#####
###人口数据

# write.csv(GBD_population,file = "GBD_population.csv")
# GBD_population<-read.csv("GBD_population.csv")
GBD_population$age_name<-gsub(" years","",GBD_population$age_name)

#GBD_population <- GBD_population[!duplicated(GBD_population),]
#GBD_Both_population<- subset(GBD_population,GBD_population$sex_name =="Both")
GBD_Female_population<- subset(GBD_population,GBD_population$sex_name =="Female")
#GBD_Male_population<- subset(GBD_population,GBD_population$sex_name =="Male")



###### 2020-2030年人口学数据#####
prediction_var_name <- c("location_name", "sex", "year_id", "age_group_name", "val")
GBD_Female_population_prediction <- fread("IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv") %>%
  dplyr::select(prediction_var_name) %>%
  dplyr::filter(location_name %in% 'Global' & year_id %in% 2022:2036
                & sex %in% "Female")
unique(GBD_Female_population_prediction$age_group_name)

## 由于预测人口数据没有<1的年龄数据，因此我们需要进行转换，将Early Neonatal,Late Neonatal, Post Neonatal,合并成<1的年龄数据
## 筛选`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据并根据location_name,sex,year_id 进行分组后对3个年龄的val值相加得到<1 year的人口学数据
## 同时加上1-4岁的数据，组成<5岁的人口数据
GBD_Female_5year <- GBD_Female_population_prediction %>% 
  filter(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4")) %>%
  group_by(location_name,sex,year_id) %>% 
  summarise(val=sum(val)) %>%
  mutate(age_group_name="<5")

## 再将 "Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4"数据去除,加上<5 year的人口学数据
GBD_Female_population_prediction <- GBD_Female_population_prediction %>% filter(!(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","All Ages","1 to 4"))) %>%
  rbind(GBD_Female_5year)

names(GBD_Female_population_prediction)[names(GBD_Female_population_prediction) == 'age_group_name'] <- 'age_name'

GBD_Female_population_prediction$age_name<-gsub(" to ","-",GBD_Female_population_prediction$age_name)
GBD_Female_population_prediction$age_name<-gsub(" plus","+",GBD_Female_population_prediction$age_name)

unique(GBD_Female_population_prediction$age_name)
unique(IBD_in_Female$age_name)

colnames(GBD_Female_population_prediction)<-var_name
#####合并人口学数据1990-2036#####
GBD <- rbind(GBD_Female_population, GBD_Female_population_prediction)
GBD$age_name<-factor(GBD$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                              "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                              "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                              "90-94", "95+"))
unique(GBD$age_name)





# 整理人口学数据变成BAPC能够识别的数据形式

GBD_Global_Female <- subset(GBD,location_name=="Global" & sex_name=="Female")
GBD_Global_Female$age_name<-factor(GBD_Global_Female$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                          "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                          "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                          "90-94", "95+"))
GBD_Global_Female_n <- dcast(data=GBD_Global_Female, year~age_name, value.var=c("val")) %>% as.data.frame()

#改行名
rownames(GBD_Global_Female_n) <- GBD_Global_Female_n$year

GBD_Global_Female_n <- GBD_Global_Female_n[,-1]

GBD_Global_Female_n <- apply(GBD_Global_Female_n, c(1,2), as.numeric) %>% as.data.frame()
GBD_Global_Female_n <- apply(GBD_Global_Female_n, c(1,2), round) %>% as.data.frame()



# 补充没有发病人数数据的年份
IBD_pro2 <- matrix(data=NA, nrow=2036-2021, ncol=ncol(GBD_Global_Female_n)) %>% as.data.frame()
rownames(IBD_pro2) <- seq(2022, 2036, 1)
colnames(IBD_pro2) <- names(IBD_in_Female_n)

IBD_pro2_n <- rbind(IBD_in_Female_n, IBD_pro2)
IBD_pro2_n <- apply(IBD_pro2_n, c(1,2), as.numeric) %>% as.data.frame()
IBD_pro2_n <- apply(IBD_pro2_n, c(1,2), round) %>% as.data.frame()

require(INLA)
#sum(wstand)
# 模型预测
Schizophrenia_Female_input <- APCList(IBD_pro2_n, GBD_Global_Female_n, gf=5)##gf为年份间隔
Schizophrenia_Female_bapc_result <- BAPC(Schizophrenia_Female_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)

par(ann=FALSE)
par(mar = c(2.5, 4, 2, 2) )
p5<-plotBAPC(Schizophrenia_Female_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASPR of Female ",xlab = "Year", ylab = "ASPR (per 100 000)")
grid.text("F", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p5 <- recordPlot()
replayPlot(p5)




#提取数据
Female_de =data.frame(Schizophrenia_Female_bapc_result@agestd.rate)
fd =data.frame(Schizophrenia_Female_bapc_result@pyrs)


###全体人口

GBD_Global_Both_n <- GBD_Global_Female_n + GBD_Global_Male_n

IBD_pro3_n <- IBD_pro_n + IBD_pro2_n

Schizophrenia_Both_input <- APCList(IBD_pro3_n, GBD_Global_Both_n, gf=5)##gf为年份间隔
Schizophrenia_Both_bapc_result <- BAPC(Schizophrenia_Both_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)


par(ann=FALSE)
par(mar = c(2.5, 4, 2, 2) )
p6<-plotBAPC(Schizophrenia_Both_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASPR of Both ",xlab = "Year", ylab = "ASPR (per 100 000)")
grid.text("D", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p6 <- recordPlot()
replayPlot(p6)



####DALYs####
#####先处理发生人数数据#####
IBD_in_Male<- subset(IBD_Global,
                     (IBD_Global$age_name %in% age1 ) &
                       IBD_Global$sex_name=="Male"&
                       IBD_Global$location_name=='Global'&
                       IBD_Global$metric_name== 'Number' &
                       IBD_Global$measure_name=='DALYs (Disability-Adjusted Life Years)') #这些指标可以改

unique(IBD_in_Male$age_name)
IBD_in_Male$age_name<-gsub(" years","",IBD_in_Male$age_name)
IBD_in_Male$age_name <- factor(IBD_in_Male$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                "90-94", "95+"))

# 提取数据Measure_name,age_name,year,val
IBD_in_Male <- IBD_in_Male[,c("measure_name", "age_name","year","val")]

#长转宽
IBD_in_Male_n <- reshape2::dcast(data=IBD_in_Male, year ~ age_name, value.var="val")
rownames(IBD_in_Male_n) <- IBD_in_Male_n$year
IBD_in_Male_n <- IBD_in_Male_n[,-1]


#IBD_in_Male_n <- apply(IBD_in_Male_n,c(1,2),as.integer) %>% as.data.frame
####含义####
IBD_in_Male_n <- apply(IBD_in_Male_n,c(1,2),round) %>% as.data.frame



####人口数据#####
###人口数据

var_name <- c("location_name", "sex_name", "year", "age_name", "val") 
GBD_population  <-  data.frame()
#names(GBD_population) = var_name
path = "C:\\Users\\fengz\\Desktop\\精神分裂症GBD\\GBD_population"
fileName = dir(path)
fileName
GBD_population <- data.frame()

#population<-data.frame()
for(k in 1:length(fileName)){
  data = read.csv(file = paste(path,fileName[k],sep = "\\"),
                  header = T,stringsAsFactors = F)
  GBD_population=rbind(GBD_population,data)
}
GBD_population<-GBD_population%>% dplyr::select(var_name) %>% 
  filter(location_name %in% 'Global' & age_name %in% age1 )

# write.csv(GBD_population,file = "GBD_population.csv")
# GBD_population<-read.csv("GBD_population.csv")
GBD_population$age_name<-gsub(" years","",GBD_population$age_name)

#GBD_population <- GBD_population[!duplicated(GBD_population),]
#GBD_Both_population<- subset(GBD_population,GBD_population$sex_name =="Both")
#GBD_Female_population<- subset(GBD_population,GBD_population$sex_name =="Female")
GBD_Male_population<- subset(GBD_population,GBD_population$sex_name =="Male")



###### 2020-2030年人口学数据#####
prediction_var_name <- c("location_name", "sex", "year_id", "age_group_name", "val")
GBD_Male_population_prediction <- fread("IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv") %>%
  dplyr::select(prediction_var_name) %>%
  dplyr::filter(location_name %in% 'Global' & year_id %in% 2022:2036
                & sex %in% "Male")
unique(GBD_Male_population_prediction$age_group_name)

## 由于预测人口数据没有<1的年龄数据，因此我们需要进行转换，将Early Neonatal,Late Neonatal, Post Neonatal,合并成<1的年龄数据
## 筛选`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据并根据location_name,sex,year_id 进行分组后对3个年龄的val值相加得到<1 year的人口学数据
## 同时加上1-4岁的数据，组成<5岁的人口数据
GBD_5year <- GBD_Male_population_prediction %>% 
  filter(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4")) %>%
  group_by(location_name,sex,year_id) %>% 
  summarise(val=sum(val)) %>%
  mutate(age_group_name="<5")

## 再将 "Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4"数据去除,加上<5 year的人口学数据
GBD_Male_population_prediction <- GBD_Male_population_prediction %>% filter(!(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","All Ages","1 to 4"))) %>%
  rbind(GBD_5year)

names(GBD_Male_population_prediction)[names(GBD_Male_population_prediction) == 'age_group_name'] <- 'age_name'

GBD_Male_population_prediction$age_name<-gsub(" to ","-",GBD_Male_population_prediction$age_name)
GBD_Male_population_prediction$age_name<-gsub(" plus","+",GBD_Male_population_prediction$age_name)

unique(GBD_Male_population_prediction$age_name)
unique(IBD_in_Male$age_name)

colnames(GBD_Male_population_prediction)<-var_name
#####合并人口学数据1990-2036#####
GBD <- rbind(GBD_Male_population, GBD_Male_population_prediction)
GBD$age_name<-factor(GBD$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                              "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                              "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                              "90-94", "95+"))
unique(GBD$age_name)





# 整理人口学数据变成BAPC能够识别的数据形式

GBD_Global_Male <- subset(GBD,location_name=="Global" & sex_name=="Male")
GBD_Global_Male$age_name<-factor(GBD_Global_Male$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                      "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                      "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                      "90-94", "95+"))
GBD_Global_Male_n <- dcast(data=GBD_Global_Male, year~age_name, value.var=c("val")) %>% as.data.frame()

#改行名
rownames(GBD_Global_Male_n) <- GBD_Global_Male_n$year

GBD_Global_Male_n <- GBD_Global_Male_n[,-1]

GBD_Global_Male_n <- apply(GBD_Global_Male_n, c(1,2), as.numeric) %>% as.data.frame()
GBD_Global_Male_n <- apply(GBD_Global_Male_n, c(1,2), round) %>% as.data.frame()



# 补充没有发病人数数据的年份
IBD_pro <- matrix(data=NA, nrow=2036-2021, ncol=ncol(GBD_Global_Male_n)) %>% as.data.frame()
rownames(IBD_pro) <- seq(2022, 2036, 1)
colnames(IBD_pro) <- names(IBD_in_Male_n)

IBD_pro_n <- rbind(IBD_in_Male_n, IBD_pro)
IBD_pro_n <- apply(IBD_pro_n, c(1,2), as.numeric) %>% as.data.frame()
IBD_pro_n <- apply(IBD_pro_n, c(1,2), round) %>% as.data.frame()

require(INLA)
#sum(wstand)
# 模型预测
Schizophrenia_Male_input <- APCList(IBD_pro_n, GBD_Global_Male_n, gf=5)##gf为年份间隔
Schizophrenia_Male_bapc_result <- BAPC(Schizophrenia_Male_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)

par(ann=FALSE)
par(mar = c(4, 4, 2, 2) )
p7<-plotBAPC(Schizophrenia_Male_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASDR of Male ",xlab = "Year", ylab = "ASDR (per 100 000)")
grid.text("H", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p7 <- recordPlot()
replayPlot(p7)




#提取数据
Male_de =data.frame(Schizophrenia_Male_bapc_result@agestd.rate)


fs=data.frame(Schizophrenia_Male_input@pyrs)





###女性发病率BAPC

# 标准年龄结构数据age_stand
age_stand <- read.csv("age_stand.csv")
#标准构成比
wstand <- c(age_stand$std_population[1:2] %>% as.numeric() %>% sum(),
            age_stand$std_population[3:21] %>% as.numeric())/sum(age_stand$std_population[1:21])
wstand
sum(wstand)





IBD_Global <- read.csv('IBD_Global.csv')
########Both#######
#####先处理发生人数数据#####
IBD_in_Female<- subset(IBD_Global,
                       (IBD_Global$age_name %in% age1 ) &
                         IBD_Global$sex_name=="Female"&
                         IBD_Global$location_name=='Global'&
                         IBD_Global$metric_name== 'Number' &
                         IBD_Global$measure_name=='DALYs (Disability-Adjusted Life Years)') #这些指标可以改

unique(IBD_in_Female$age_name)
IBD_in_Female$age_name<-gsub(" years","",IBD_in_Female$age_name)
IBD_in_Female$age_name <- factor(IBD_in_Female$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                    "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                    "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                    "90-94", "95+"))

# 提取数据Measure_name,age_name,year,val
IBD_in_Female <- IBD_in_Female[,c("measure_name", "age_name","year","val")]

#长转宽
IBD_in_Female_n <- reshape2::dcast(data=IBD_in_Female, year ~ age_name, value.var="val")
rownames(IBD_in_Female_n) <- IBD_in_Female_n$year
IBD_in_Female_n <- IBD_in_Female_n[,-1]


#IBD_in_Female_n <- apply(IBD_in_Female_n,c(1,2),as.integer) %>% as.data.frame
####含义####
IBD_in_Female_n <- apply(IBD_in_Female_n,c(1,2),round) %>% as.data.frame



####人口数据#####
###人口数据

# write.csv(GBD_population,file = "GBD_population.csv")
# GBD_population<-read.csv("GBD_population.csv")
GBD_population$age_name<-gsub(" years","",GBD_population$age_name)

#GBD_population <- GBD_population[!duplicated(GBD_population),]
#GBD_Both_population<- subset(GBD_population,GBD_population$sex_name =="Both")
GBD_Female_population<- subset(GBD_population,GBD_population$sex_name =="Female")
#GBD_Male_population<- subset(GBD_population,GBD_population$sex_name =="Male")



###### 2020-2030年人口学数据#####
prediction_var_name <- c("location_name", "sex", "year_id", "age_group_name", "val")
GBD_Female_population_prediction <- fread("IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv") %>%
  dplyr::select(prediction_var_name) %>%
  dplyr::filter(location_name %in% 'Global' & year_id %in% 2022:2036
                & sex %in% "Female")
unique(GBD_Female_population_prediction$age_group_name)

## 由于预测人口数据没有<1的年龄数据，因此我们需要进行转换，将Early Neonatal,Late Neonatal, Post Neonatal,合并成<1的年龄数据
## 筛选`Early Neonatal`,`Late Neonatal`, `Post Neonatal`数据并根据location_name,sex,year_id 进行分组后对3个年龄的val值相加得到<1 year的人口学数据
## 同时加上1-4岁的数据，组成<5岁的人口数据
GBD_Female_5year <- GBD_Female_population_prediction %>% 
  filter(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4")) %>%
  group_by(location_name,sex,year_id) %>% 
  summarise(val=sum(val)) %>%
  mutate(age_group_name="<5")

## 再将 "Early Neonatal","Late Neonatal", "Post Neonatal","1 to 4"数据去除,加上<5 year的人口学数据
GBD_Female_population_prediction <- GBD_Female_population_prediction %>% filter(!(age_group_name %in% c("Early Neonatal","Late Neonatal", "Post Neonatal","All Ages","1 to 4"))) %>%
  rbind(GBD_Female_5year)

names(GBD_Female_population_prediction)[names(GBD_Female_population_prediction) == 'age_group_name'] <- 'age_name'

GBD_Female_population_prediction$age_name<-gsub(" to ","-",GBD_Female_population_prediction$age_name)
GBD_Female_population_prediction$age_name<-gsub(" plus","+",GBD_Female_population_prediction$age_name)

unique(GBD_Female_population_prediction$age_name)
unique(IBD_in_Female$age_name)

colnames(GBD_Female_population_prediction)<-var_name
#####合并人口学数据1990-2036#####
GBD <- rbind(GBD_Female_population, GBD_Female_population_prediction)
GBD$age_name<-factor(GBD$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                              "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                              "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                              "90-94", "95+"))
unique(GBD$age_name)





# 整理人口学数据变成BAPC能够识别的数据形式

GBD_Global_Female <- subset(GBD,location_name=="Global" & sex_name=="Female")
GBD_Global_Female$age_name<-factor(GBD_Global_Female$age_name, levels = c("<5", "5-9", "10-14", "15-19",
                                                                          "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", 
                                                                          "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", 
                                                                          "90-94", "95+"))
GBD_Global_Female_n <- dcast(data=GBD_Global_Female, year~age_name, value.var=c("val")) %>% as.data.frame()

#改行名
rownames(GBD_Global_Female_n) <- GBD_Global_Female_n$year

GBD_Global_Female_n <- GBD_Global_Female_n[,-1]

GBD_Global_Female_n <- apply(GBD_Global_Female_n, c(1,2), as.numeric) %>% as.data.frame()
GBD_Global_Female_n <- apply(GBD_Global_Female_n, c(1,2), round) %>% as.data.frame()



# 补充没有发病人数数据的年份
IBD_pro2 <- matrix(data=NA, nrow=2036-2021, ncol=ncol(GBD_Global_Female_n)) %>% as.data.frame()
rownames(IBD_pro2) <- seq(2022, 2036, 1)
colnames(IBD_pro2) <- names(IBD_in_Female_n)

IBD_pro2_n <- rbind(IBD_in_Female_n, IBD_pro2)
IBD_pro2_n <- apply(IBD_pro2_n, c(1,2), as.numeric) %>% as.data.frame()
IBD_pro2_n <- apply(IBD_pro2_n, c(1,2), round) %>% as.data.frame()

require(INLA)
#sum(wstand)
# 模型预测
Schizophrenia_Female_input <- APCList(IBD_pro2_n, GBD_Global_Female_n, gf=5)##gf为年份间隔
Schizophrenia_Female_bapc_result <- BAPC(Schizophrenia_Female_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)

par(ann=FALSE)
par(mar = c(4, 4, 2, 2) )
p8<-plotBAPC(Schizophrenia_Female_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASDR of Female ",xlab = "Year", ylab = "ASDR (per 100 000)")
grid.text("I", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p8 <- recordPlot()
replayPlot(p8)



#提取数据
Female_de =data.frame(Schizophrenia_Female_bapc_result@agestd.rate)
fd =data.frame(Schizophrenia_Female_bapc_result@pyrs)


###全体人口

GBD_Global_Both_n <- GBD_Global_Female_n + GBD_Global_Male_n

IBD_pro3_n <- IBD_pro_n + IBD_pro2_n

Schizophrenia_Both_input <- APCList(IBD_pro3_n, GBD_Global_Both_n, gf=5)##gf为年份间隔
Schizophrenia_Both_bapc_result <- BAPC(Schizophrenia_Both_input, predict=list(npredict=15, retro=T), secondDiff=FALSE, stdweight=wstand, verbose=F)


par(ann=FALSE)
par(mar = c(4, 4, 2, 2) )
p9<-plotBAPC(Schizophrenia_Both_bapc_result, 
             scale=10^5, 
             type = 'ageStdRate', 
             showdata = TRUE)
title(main = "ASDR of Both ",xlab = "Year", ylab = "ASDR (per 100 000)")
p9 <- recordPlot()
replayPlot(p9)
grid.text("G", x = unit(0.015, "npc"), y = unit(0.97, "npc"), 
          gp = gpar(fontsize = 17, fontface = "bold"))
p9 <- recordPlot()
replayPlot(p9)

p1
p2
p3
p4
p5
p6
p7
p8
p9



p4 <- image_read("3.png")
p5 <- image_read("6.png")
p6 <- image_read("9.png")


combined_image <- image_append(c(p4, p5, p6), stack = TRUE)
image_write(combined_image, "BAPC_final_3.png")




