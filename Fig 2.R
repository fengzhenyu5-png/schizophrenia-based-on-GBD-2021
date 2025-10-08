##不同年份疾病负担的变化趋势##

setwd("D:\\experiment software\\GBD\\GBD result\\01\\04 biaxial")
library(ggplot2)
library(reshape2)
library(dplyr)
library('readxl')
library('ggthemes')
#install.packages("ggthemes")
options(scipen=200) #关闭科学计数法


##第一步 发病率##
CNSC_Global <- read.csv('IBD_Global.csv',header = T)  
CNSC_Global <- CNSC_Global[,c(1,3,5,7,9,13,14,15,16,17)] 
colnames(CNSC_Global) <- c("X", "measure","location","sex","age","metric","year","val","upper","lower")
unique(CNSC_Global$age)

#提取所需要的数据
data1<- subset(CNSC_Global,
               CNSC_Global$sex!="Both"& #提取所有性别
                 CNSC_Global$location=='Global'& #提取全球
                 (CNSC_Global$metric %in% c('Number','Rate') ) & #提取人数及10万人发病人数
                 CNSC_Global$measure =='Incidence') #提取发病率
unique(data1$metric)

str(data1)

#筛选所需要的数据
data2 <- data1[,c("sex","age","metric","year","val","upper","lower")] 

# 绘制图表
p21 <- ggplot() +
  geom_bar(data = subset(data2, age =="All ages"), 
           mapping=aes(x = year, y = val, fill = sex), 
           stat = "identity", 
           position = position_dodge(width = 0.8), 
           width = 0.8,color = "black")+
  geom_errorbar(data = subset(data2, age =="All ages"),  
                mapping=aes(x = year, ymin = lower, ymax = upper, 
                            group =sex ), 
                position = position_dodge(width = 0.8), 
                width = 0.4, 
                color = "black")+
  geom_line(data = subset(data2, age =="Age-standardized"),
            aes(x = year, y = val*20000, color = sex),                   #这里的数值是左侧是右侧的“倍数”
            size = 1) +
  geom_line(data = subset(data2, age =="Age-standardized"), aes(x = year, y = upper*20000,  color = sex,group=sex),  linetype = "dashed",size=1)+
  geom_line(data = subset(data2, age =="Age-standardized"), aes(x = year, y = lower*20000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  scale_y_continuous(
    name = "Incident cases",
    limits = c(0, max(data2$val[data2$metric == "Number"], na.rm = TRUE) * 1.5),
    expand=c(0,0),
    sec.axis = sec_axis(~ . * 0.00005, name = "Age-standardized Incidence 
rate (per 100,000)")                                                  #这里的数值= 1/"倍数"
  ) +
  scale_fill_manual(values = c("lightpink", "skyblue","red", "blue"),
                    name = "Number",                                        ##color #ffaa00 黄  #1240ab  深蓝
                    labels = c("Female (number, 95%UI)","Male (number, 95%UI)"))+
  scale_color_manual(values = c("#e31a1c", "#1f78b4"), 
                     name = "Rate",                 ##e31a1c 红 #1f78b4蓝
                     labels = c("Female (rate, 95%UI)","Male (rate, 95%UI)"))+
  scale_x_continuous(breaks = seq(1990, 2021, 1))+
  labs(x = "") +
  theme_classic() +
  theme(axis.text.x=element_blank())+
  theme(legend.box = "horizontal",           #多个图例的排列方向
        legend.box.just = "top",          #多个图例的对齐方式"top", "bottom", "left", or "right" 
        legend.box.margin = margin(10,10,10,10))+
  theme(legend.position = c(.3, .93))+
  theme(axis.title.y=element_text(margin=margin(r=20),size=12),
        axis.title.y.right=element_text(margin=margin(l=20),size=12))+
  theme(legend.title=element_blank())                    #移除图例的标题“number”、“rate”


print(p21)


##患病率##
data3<- subset(CNSC_Global,
               CNSC_Global$sex!="Both"& #提取所有性别
                 CNSC_Global$location=='Global'& #提取全球
                 (CNSC_Global$metric %in% c('Number','Rate') ) & #提取人数及10万人发病人数
                 CNSC_Global$measure =='Prevalence') 

p22 <- ggplot() +
  geom_bar(data = subset(data3, age =="All ages"), 
           mapping=aes(x = year, y = val, fill = sex), 
           stat = "identity", 
           position = position_dodge(width = 0.8), 
           width = 0.8,color = "black")+
  geom_errorbar(data = subset(data3, age =="All ages"),  
                mapping=aes(x = year, ymin = lower, ymax = upper, 
                            group =sex ), 
                position = position_dodge(width = 0.8), 
                width = 0.4, 
                color = "black")+
  geom_line(data = subset(data3, age =="Age-standardized"),
            aes(x = year, y = val*20000, color = sex),                   #这里的数值是左侧是右侧的“倍数”
            size = 1) +
  geom_line(data = subset(data3, age =="Age-standardized"), aes(x = year, y = upper*20000,  color = sex,group=sex),  linetype = "dashed",size=1)+
  geom_line(data = subset(data3, age =="Age-standardized"), aes(x = year, y = lower*20000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  scale_y_continuous(
    name = "Prevalence cases",
    limits = c(0, max(data3$val[data3$metric == "Number"], na.rm = TRUE) * 1.2),
    expand=c(0,0),
    sec.axis = sec_axis(~ . * 0.00005, name = "Age-standardized Prevalence 
rate (per 100,000)")                                                  #这里的数值= 1/"倍数"
  ) +
  scale_fill_manual(values = c("lightpink", "skyblue","red", "blue"),
                    name = "Number",                                        ##color #ffaa00 黄  #1240ab  深蓝
                    labels = c("Female (number, 95%UI)","Male (number, 95%UI)"))+
  scale_color_manual(values = c("#e31a1c", "#1f78b4"), 
                     name = "Rate",                 ##e31a1c 红 #1f78b4蓝
                     labels = c("Female (rate, 95%UI)","Male (rate, 95%UI)"))+
  scale_x_continuous(breaks = seq(1990, 2021, 1))+
  labs(x = "") +
  theme_classic() +
  theme(axis.text.x=element_blank())+
  guides(fill="none")+
  guides(color="none")+
  theme(axis.title.y=element_text(margin=margin(r=20),size=12),
        axis.title.y.right=element_text(margin=margin(l=20),size=12))

print(p22)

##疾病负担 DALYs##
unique(CNSC_Global$measure)

data7<- subset(CNSC_Global,
               CNSC_Global$sex!="Both"& #提取所有性别
                 CNSC_Global$location=='Global'& #提取全球
                 (CNSC_Global$metric %in% c('Number','Rate') ) & #提取人数及10万人DALYs
                 CNSC_Global$measure =='DALYs (Disability-Adjusted Life Years)') #提取DALYs

data8 <- data7[,c("sex","age","metric","year","val","upper","lower")]

# 绘制图表
p24 <- ggplot() +
  geom_bar(data = subset(data8, age =="All ages"), 
           mapping=aes(x = year, y = val, fill = sex), 
           stat = "identity", 
           position = position_dodge(width = 0.8), 
           width = 0.8,color = "black")+
  geom_errorbar(data = subset(data8, age =="All ages"),  
                mapping=aes(x = year, ymin = lower, ymax = upper, 
                            group =sex ), 
                position = position_dodge(width = 0.8), 
                width = 0.4, 
                color = "black")+
  geom_line(data = subset(data8, age =="Age-standardized"),
            aes(x = year, y = val*20000, color = sex),
            size = 1) +
  geom_line(data = subset(data8, age =="Age-standardized"), aes(x = year, y = upper*20000,  color = sex,group=sex),  linetype = "dashed",size=1)+
  geom_line(data = subset(data8, age =="Age-standardized"), aes(x = year, y = lower*20000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  scale_y_continuous(
    name = "DALYs cases",
    limits = c(0, max(data8$val[data8$metric == "Number"], na.rm = TRUE) * 1.3),
    expand=c(0,0),
    sec.axis = sec_axis(~ . * 0.00005, name = "Age-standardized DALYs 
rate (per 100,000)")
  ) +
  scale_fill_manual(values = c("lightpink", "skyblue","red", "blue"), name = "Number") +
  scale_color_manual(values = c("#e31a1c", "#1f78b4"), name = "Rate") +
  scale_x_continuous(breaks = seq(1990, 2021, 1))+
  labs(x = "Year") +
  theme_classic() +
  guides(fill="none")+
  guides(color="none")+
  theme(axis.text.x=element_text(angle=45))+
  theme(axis.text.x=element_text(margin=margin(t=7)))+
  theme(axis.title.y=element_text(margin=margin(r=20),size=12),
        axis.title.y.right=element_text(margin=margin(l=20),size=12))

print(p24)

#####合并图片#####

install.packages("patchwork")
library(patchwork)
p21 / p22 / p24
