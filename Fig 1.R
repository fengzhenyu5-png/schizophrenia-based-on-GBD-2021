##不同年龄疾病负担的变化趋势##

setwd("D:\\experiment software\\GBD\\GBD result\\01\\04 biaxial")
library(ggplot2)
library(reshape2)
library(dplyr)
library('readxl')
options(scipen=200) #关闭科学计数法

CNSC_Global <- read.csv('IBD_Global.csv',header = T)  
CNSC_Global <- CNSC_Global[,c(1,3,5,7,9,13,14,15,16,17)] 
colnames(CNSC_Global) <- c("X", "measure","location","sex","age","metric","year","val","upper","lower")
age1 <- c("<5 years","5-9 years","10-14 years","15-19 years","20-24 years",
          "25-29 years","30-34 years","35-39 years","40-44 years","45-49 years",
          "50-54 years","55-59 years","60-64 years","65-69 years","70-74 years",
          "75-79 years","80-84 years","85-89 years","90-94 years","95+ years")   ###20个年龄组

###发病率

data11<- subset(CNSC_Global,
                CNSC_Global$year =='2021'&
                  (CNSC_Global$age %in% age1)&
                  CNSC_Global$sex!="Both"&                         #提取性别中排除Both
                  CNSC_Global$location=='Global'&                  #提取全球
                  (CNSC_Global$metric %in% c('Number','Rate') ) &   #提取人数及10万人发病人数
                  CNSC_Global$measure =='Incidence')               #提取发病率

data12<- data11[,c("sex","age","metric","val","upper","lower")] 
#年龄数据的处理，删除year 文字
data12$age<-gsub(" years","",data12$age)
#因子化,按年龄排序
data12$age <- factor(data12$age, levels = c("<5", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95+"))
# 按照 sex 和 age 进行排序
data12 <- data12[order(data12$sex, data12$age),]
data12$Sex<-as.factor(data12$sex)

age2 <- c("<5","5-9","10-14","15-19","20-24",
          "25-29","30-34","35-39","40-44","45-49",
          "50-54","55-59","60-64","65-69","70-74",
          "75-79","80-84","85-89","90-94","95+") 


# 绘制图表
p31 <- ggplot() +
  geom_bar(data = subset(data12, metric=="Number"), 
           mapping=aes(x = age, y = val, fill = sex), 
           stat = "identity", 
           position = position_dodge(width = 0.8), 
           width = 0.8,color = "black")+
  geom_errorbar(data = subset(data12, metric=="Number"),  
                mapping=aes(x = age, ymin = lower, ymax = upper, 
                            group =sex ), 
                position = position_dodge(width = 0.8), 
                width = 0.4, 
                color = "black")+
  geom_line(data = subset(data12, metric=="Rate"),
            aes(x = age, y = val*1000, color = sex,group=sex),                   #这里的数值是左侧是右侧的“倍数”
            size = 1) +
  geom_line(data = subset(data12, metric=="Rate"), aes(x = age, y = upper*1000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  geom_line(data = subset(data12, metric=="Rate"), aes(x = age, y = lower*1000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  scale_y_continuous(
    name = "Incident cases",
    limits = c(0, max(data12$val[data12$metric == "Number"], na.rm = TRUE) * 1.8),
    expand=c(0,0),
    sec.axis = sec_axis(~ . * 0.001, name = "Incidence rate （per 100,000）")     #这里的数值= 1/"倍数"
  ) +
  scale_fill_manual(values = c("lightpink", "skyblue","red", "blue"),     ##color #ffaa00 黄  #1240ab  深蓝 
                    name = "Number",  
                    labels = c("Female (number, 95%UI)","Male (number, 95%UI)"))+
  scale_color_manual(values = c("#e31a1c", "#1f78b4"),                   ##e31a1c 红 #1f78b4蓝
                     name = "Rate",
                     labels = c("Female (rate, 95%UI)","Male (rate, 95%UI)"))+               
  labs(x = "") +
  theme_classic() +
  theme(axis.text.x=element_blank())+
  theme(legend.box = "horizontal",           #多个图例的排列方向
        legend.box.just = "top",          #多个图例的对齐方式"top", "bottom", "left", or "right" 
        legend.box.margin = margin(10,10,10,10))+
  theme(legend.position = c(.3, .93))+
  theme(axis.title.y=element_text(margin=margin(r=20),size=12),
        axis.title.y.right=element_text(margin=margin(l=20),size=12))+
  theme(legend.title=element_blank())  



print(p31)


###患病率


data15<- subset(CNSC_Global,
                CNSC_Global$year =='2021'&
                  (CNSC_Global$age %in% age1)&
                  CNSC_Global$sex!="Both"&                         #提取性别中排除Both
                  CNSC_Global$location=='Global'&                  #提取全球
                  (CNSC_Global$metric %in% c('Number','Rate') ) &   #提取人数及10万人发病人数
                  CNSC_Global$measure =='Prevalence')               #提取发病率

data16<- data15[,c("sex","age","metric","val","upper","lower")] 
#年龄数据的处理，删除year 文字
data16$age<-gsub(" years","",data16$age)
#因子化,按年龄排序
data16$age <- factor(data16$age, levels = c("<5", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95+"))
# 按照 sex 和 age 进行排序
data16 <- data16[order(data16$sex, data16$age),]
data16$Sex<-as.factor(data16$sex)


# 绘制图表
p33 <- ggplot() +
  geom_bar(data = subset(data16, metric=="Number"), 
           mapping=aes(x = age, y = val, fill = sex), 
           stat = "identity", 
           position = position_dodge(width = 0.8), 
           width = 0.8,color = "black")+
  geom_errorbar(data = subset(data16, metric=="Number"),  
                mapping=aes(x = age, ymin = lower, ymax = upper, 
                            group =sex ), 
                position = position_dodge(width = 0.8), 
                width = 0.4, 
                color = "black")+
  geom_line(data = subset(data16, metric=="Rate"),
            aes(x = age, y = val*1000, color = sex,group=sex),                   #这里的数值是左侧是右侧的“倍数”
            size = 0.8) +
  geom_line(data = subset(data16, metric=="Rate"), aes(x = age, y = upper*1000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  geom_line(data = subset(data16, metric=="Rate"), aes(x = age, y = lower*1000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  scale_y_continuous(
    name = "Prevalence",
    limits = c(0, max(data16$val[data16$metric == "Number"], na.rm = TRUE) * 1.3),
    expand=c(0,0),
    sec.axis = sec_axis(~ . * 0.001, name = "Prevalence rate (per 100,000)")     #这里的数值= 1/"倍数"
  ) +
  scale_fill_manual(values = c("lightpink", "skyblue","red", "blue"), name = "Number") +   ##color #ffaa00 黄  #1240ab  深蓝 
  scale_color_manual(values = c("#e31a1c", "#1f78b4"), name = "Rate") +                 ##e31a1c 红 #1f78b4蓝
  labs(x = "") +
  theme_classic() +
  theme(axis.text.x=element_blank())+
  guides(fill="none")+
  guides(color="none")+
  theme(axis.title.y=element_text(margin=margin(r=20),size=12),
        axis.title.y.right=element_text(margin=margin(l=20),size=12))


print(p33)


###DALYs

data17<- subset(CNSC_Global,
                CNSC_Global$year =='2021'&
                  (CNSC_Global$age %in% age1)&
                  CNSC_Global$sex!="Both"&                         #提取性别中排除Both
                  CNSC_Global$location=='Global'&                  #提取全球
                  (CNSC_Global$metric %in% c('Number','Rate') ) &   #提取人数及10万人发病人数
                  CNSC_Global$measure =='DALYs (Disability-Adjusted Life Years)')               #提取发病率

data18<- data17[,c("sex","age","metric","val","upper","lower")] 
#年龄数据的处理，删除year 文字
data18$age<-gsub(" years","",data18$age)
#因子化,按年龄排序
data18$age <- factor(data18$age, levels = c("<5", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95+"))
# 按照 sex 和 age 进行排序
data18 <- data18[order(data18$sex, data18$age),]
data18$Sex<-as.factor(data18$sex)


# 绘制图表
p34 <- ggplot() +
  geom_bar(data = subset(data18, metric=="Number"), 
           mapping=aes(x = age, y = val, fill = sex), 
           stat = "identity", 
           position = position_dodge(width = 0.8), 
           width = 0.8,color = "black")+
  geom_errorbar(data = subset(data18, metric=="Number"),  
                mapping=aes(x = age, ymin = lower, ymax = upper, 
                            group =sex ), 
                position = position_dodge(width = 0.8), 
                width = 0.4, 
                color = "black")+
  geom_line(data = subset(data18, metric=="Rate"),
            aes(x = age, y = val*1000, color = sex,group=sex),                   #这里的数值是左侧是右侧的“倍数”
            size = 0.8) +
  geom_line(data = subset(data18, metric=="Rate"), aes(x = age, y = upper*1000,  color = sex,group=sex),  linetype = "dashed",size=1)+
  geom_line(data = subset(data18, metric=="Rate"), aes(x = age, y = lower*1000,  color = sex,group=sex),  linetype = "dashed",size=1) +
  scale_y_continuous(
    name = "DALYs cases",
    limits = c(0, max(data18$val[data18$metric == "Number"], na.rm = TRUE) * 1.5),
    expand=c(0,0),
    sec.axis = sec_axis(~ . * 0.001, name = "DALYs rate (per 100,000)")     #这里的数值= 1/"倍数"
  ) +
  scale_fill_manual(values = c("lightpink", "skyblue","red", "blue"), name = "Number") +   ##color #ffaa00 黄  #1240ab  深蓝 
  scale_color_manual(values = c("#e31a1c", "#1f78b4"), name = "Rate") +                 ##e31a1c 红 #1f78b4蓝
  labs(x = "Age") +
  theme_classic() +
  guides(fill="none")+
  guides(color="none")+
  theme(axis.text.x=element_text(angle=45))+
  theme(axis.text.x=element_text(margin=margin(t=7)))+
  theme(axis.title.y=element_text(margin=margin(r=20),size=12),
        axis.title.y.right=element_text(margin=margin(l=20),size=12))

print(p34)

#####合并图片#####


library(patchwork)
p31 / p33 / p34

