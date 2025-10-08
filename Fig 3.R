setwd("D:\\experiment software\\GBD\\GBD result\\01\\13 SDI_21regions")
library(reshape)
library(ggplot2)
library(ggrepel)
library(readxl)

CNSC <- read.csv('IBD_region.csv',header = T)  # 读取全球和21个地区的数据
CNSC <- CNSC[,c(1,3,5,7,9,13,14,15,16,17)] 
colnames(CNSC) <- c("X", "measure","location","sex","age","metric","year","val","upper","lower")
order_SDI <- read.csv('order_SDI.csv',header = F) #SDI排序文件
SDI_2021<-read.csv("SDI_2021.csv",header = T)
SDI_2021<-SDI_2021[,-1]  #删掉第一列
## 用到reshape包，将SDI数据格式从宽数据格式转换为长数据格式
SDI_2021 <- melt(SDI_2021,id.vars ='Location')

SDI_2021$variable <- as.numeric(gsub('\\X',replacement = '', SDI_2021$variable))
names(SDI_2021) <- c('location','year','SDI')

#改变量名，SDI与GBD保持一致
SDI_2021$location[which(SDI_2021$location =='Central sub-Saharan Africa')] <-'Central Sub-Saharan Africa'
SDI_2021$location[which(SDI_2021$location =='Eastern sub-Saharan Africa')] <-'Eastern Sub-Saharan Africa'
SDI_2021$location[which(SDI_2021$location =='Southern sub-Saharan Africa')] <-'Southern Sub-Saharan Africa'
SDI_2021$location[which(SDI_2021$location =='Western sub-Saharan Africa')] <-'Western Sub-Saharan Africa'



#### ASPR #####
CNSC_ASPR <- subset(CNSC, CNSC$age=='Age-standardized' & 
                      CNSC$metric== 'Rate' &
                      CNSC$measure=='Prevalence'&
                      CNSC$sex=="Both")
CNSC_ASPR <- CNSC_ASPR[,c(3,7,8)] ###选择location year val
names(CNSC_ASPR)[3] <- 'ASPR'       #第三列命名
names(CNSC_ASPR)[1] <- 'location'   #第一列命名

### 合并SDI与ASR数据
CNSC_ASPR_SDI <- merge(CNSC_ASPR,SDI_2021,by=c('location','year'))

CNSC_ASPR_SDI$location <- factor(CNSC_ASPR_SDI$location, 
                                 levels=order_SDI$V1, 
                                 ordered=TRUE)           ## location图例按照我们的顺序排列
write.csv(CNSC_ASPR_SDI,"G+21_ASPR_SDI.csv") 

##开始作图，主变量为ASR以及SDI,图形的颜色和形状根据不同区域来调整即可
#同时以所有数据画出拟合曲线

size_breaks <- seq(min(CNSC_ASPR_SDI$year), max(CNSC_ASPR_SDI$year), by = 5)
size_labels <- size_breaks

P2 <- ggplot(CNSC_ASPR_SDI, aes(SDI,ASPR)) + 
  geom_point(aes(color = location, shape= location,size=year))+
  scale_shape_manual(values = 1:22) + 
  labs(tag = "B",
       x = "",  
       y = "ASPR (per 100 000)") +
  scale_x_continuous(breaks = setdiff(seq(0.2, 0.9, by = 0.1), 0.2))+   #更改X轴坐标，需根据具体情况进行更改
  geom_smooth(colour='black',stat = "smooth",method='loess',se=F,span=0.5)+
  scale_size_continuous(breaks = size_breaks, labels = size_labels,range = c(1, 3))+
  theme_bw()+
  labs(color = "Location",  # 将 color 图例标题改为 "Location"
       shape = "Location",     # 将 shape 图例标题改为 "Location"
       size = "Year"   )+       # 将 size 图例标题改为 "Year"
  guides(size = guide_legend(order = 1),
         color = guide_legend(ncol = 1,order = 2),
         shape = guide_legend(ncol = 1,order = 2,override.aes = list(size = 4)))+
  theme(legend.position = "none")+
  theme(plot.tag = element_text(size = 15, face = "bold", color = "black"),  # 图序样式
        plot.tag.position = c(0.009, 1))+
  theme(axis.title.y=element_text(margin=margin(r=10),size=12))+
  theme(axis.text.x= element_text(size = 12))+
  theme(axis.text.y = element_text(size = 12))
P2


result2 <- cor.test(CNSC_ASPR_SDI$ASPR,CNSC_ASPR_SDI$SDI , method = "spearman")
summary(result)
rho <- round(result2$estimate, 3)
p <- round(result2$p.value, 3)
if (p < 0.001) {
  p_label <- "p < 0.001"
} else {
  p_label <- paste0("p = ", round(p, 3))
}
annotate_text <- paste("ρ =", rho, ", ",p_label)

P2.5 <- P2+
  annotate("text", x = -Inf, y = Inf, label = annotate_text, 
           hjust = -0.1, vjust = 1.5, size = 4, fontface = "bold")
P2.5


#### ASIR #####
CNSC_ASIR <- subset(CNSC, CNSC$age=='Age-standardized' & 
                      CNSC$metric== 'Rate' &
                      CNSC$measure=='Incidence'&
                      CNSC$sex=="Both")
CNSC_ASIR <- CNSC_ASIR[,c(3,7,8)] ###选择location year val
names(CNSC_ASIR)[3] <- 'ASIR'       #第三列命名
names(CNSC_ASIR)[1] <- 'location'   #第一列命名

### 合并SDI与ASR数据
CNSC_ASIR_SDI <- merge(CNSC_ASIR,SDI_2021,by=c('location','year'))

CNSC_ASIR_SDI$location <- factor(CNSC_ASIR_SDI$location, 
                                 levels=order_SDI$V1, 
                                 ordered=TRUE)           ## location图例按照我们的顺序排列
write.csv(CNSC_ASIR_SDI,"G+21_ASIR_SDI.csv") 

##开始作图，主变量为ASR以及SDI,图形的颜色和形状根据不同区域来调整即可
#同时以所有数据画出拟合曲线

size_breaks <- seq(min(CNSC_ASIR_SDI$year), max(CNSC_ASIR_SDI$year), by = 5)
size_labels <- size_breaks

P1 <- ggplot(CNSC_ASIR_SDI, aes(SDI,ASIR)) + 
  geom_point(aes(color = location, shape= location,size=year))+
  scale_shape_manual(values = 1:22) + 
  labs(tag = "A",
       x = "",  
       y = "ASIR (per 100 000)") +
  scale_x_continuous(breaks = setdiff(seq(0.2, 0.9, by = 0.1), 0.2))+   #更改X轴坐标，需根据具体情况进行更改
  geom_smooth(colour='black',stat = "smooth",method='loess',se=F,span=0.5)+
  scale_size_continuous(breaks = size_breaks, labels = size_labels,range = c(1, 3))+
  theme_bw()+
  labs(color = "Location",  # 将 color 图例标题改为 "Location"
       shape = "Location",     # 将 shape 图例标题改为 "Location"
       size = "Year"   )+       # 将 size 图例标题改为 "Year"
  guides(size = guide_legend(order = 1),
         color = guide_legend(ncol = 1,order = 2),
         shape = guide_legend(ncol = 1,order = 2,override.aes = list(size = 4)))+
  theme(legend.position = "none")+
  theme(plot.tag = element_text(size = 15, face = "bold", color = "black"),  # 图序样式
        plot.tag.position = c(0.009, 1))+
  theme(axis.text.x= element_text(size = 12))+
  theme(axis.text.y = element_text(size = 12))+
  theme(axis.title.y=element_text(margin=margin(r=10),size=12))

P1

result1 <- cor.test(CNSC_ASIR_SDI$ASIR,CNSC_ASIR_SDI$SDI , method = "spearman")
summary(result)

rho <- round(result1$estimate, 3)
p <- round(result1$p.value, 3)
if (p < 0.001) {
  p_label <- "p < 0.001"
} else {
  p_label <- paste0("p = ", round(p, 3))
}
annotate_text <- paste("ρ =", rho, ", ",p_label)

P1.5 <- P1+
  annotate("text", x = -Inf, y = Inf, label = annotate_text, 
           hjust = -0.1, vjust = 1.5, size = 4, fontface = "bold")
P1.5


#### DALYs #####
unique(CNSC$measure)
CNSC_DALYs <- subset(CNSC, CNSC$age=='Age-standardized' & 
                       CNSC$metric== 'Rate' &
                       CNSC$measure=='DALYs (Disability-Adjusted Life Years)'&
                       CNSC$sex=="Both")
CNSC_DALYs <- CNSC_DALYs[,c(3,7,8)] ###选择location year val
names(CNSC_DALYs)[3] <- 'DALYs'       #第三列命名
names(CNSC_DALYs)[1] <- 'location'   #第一列命名

### 合并SDI与ASR数据
CNSC_DALYs_SDI <- merge(CNSC_DALYs,SDI_2021,by=c('location','year'))

CNSC_DALYs_SDI$location <- factor(CNSC_DALYs_SDI$location, 
                                  levels=order_SDI$V1, 
                                  ordered=TRUE)           ## location图例按照我们的顺序排列
write.csv(CNSC_DALYs_SDI,"G+21_DALYs_SDI.csv") 

##开始作图，主变量为ASR以及SDI,图形的颜色和形状根据不同区域来调整即可
#同时以所有数据画出拟合曲线

size_breaks <- seq(min(CNSC_DALYs_SDI$year), max(CNSC_DALYs_SDI$year), by = 5)
size_labels <- size_breaks

P3 <- ggplot(CNSC_DALYs_SDI, aes(SDI,DALYs)) + 
  geom_point(aes(color = location, shape= location,size=year))+
  scale_shape_manual(values = 1:22) + 
  labs(tag = "C",
       x = "Socio-Demographic Index",  
       y = "ASDR (per 100 000)") +
  scale_x_continuous(breaks = setdiff(seq(0.2, 0.9, by = 0.1), 0.2))+   #更改X轴坐标，需根据具体情况进行更改
  geom_smooth(colour='black',stat = "smooth",method='loess',se=F,span=0.5)+
  scale_size_continuous(breaks = size_breaks, labels = size_labels,range = c(1, 3))+
  theme_bw()+
  labs(color = "Location",  # 将 color 图例标题改为 "Location"
       shape = "Location",     # 将 shape 图例标题改为 "Location"
       size = "Year"   )+       # 将 size 图例标题改为 "Year"
  guides(size = guide_legend(order = 1),
         color = guide_legend(ncol = 1,order = 2),
         shape = guide_legend(ncol = 1,order = 2,override.aes = list(size = 4)))+
  theme(legend.position = "none")+
  theme(plot.tag = element_text(size = 15, face = "bold", color = "black"),  # 图序样式
        plot.tag.position = c(0.009, 1))+
  theme(axis.text.x= element_text(size = 12))+
  theme(axis.text.y = element_text(size = 12))+
  theme(axis.title.y=element_text(margin=margin(r=10),size=12))+
  theme(axis.title.x=element_text(margin=margin(t=10),size=12))

P3

result3 <- cor.test(CNSC_DALYs_SDI$DALYs,CNSC_DALYs_SDI$SDI , method = "spearman")
summary(result)

rho <- round(result3$estimate, 3)
p <- round(result3$p.value, 3)
if (p < 0.001) {
  p_label <- "p < 0.001"
} else {
  p_label <- paste0("p = ", round(p, 3))
}
annotate_text <- paste("ρ =", rho, ", ",p_label)

P3.5 <- P3+
  annotate("text", x = -Inf, y = Inf, label = annotate_text, 
           hjust = -0.1, vjust = 1.5, size = 4, fontface = "bold")
P3.5

#####合并图片
library(cowplot)
get_legend <- function(plot) {
  legend <- cowplot::get_legend(plot + theme(legend.position = "right"),return_all = TRUE)
  return(legend)
}

legend <- get_legend(P1)
legend
library(patchwork)
P123 <- P1 / P2 / P3
P123

final_plot <- P123 + plot_layout(guides = "collect") & theme(legend.position = "right")

final_plot

P4 <- P1.5 / P2.5 / P3.5
P4
final_plot.5 <- P4 + plot_layout(guides = "collect") & theme(legend.position = "right")
final_plot.5

















#### ASPR ####
CNSC_ASPR <- subset(CNSC, CNSC$age=='Age-standardized' & 
                      CNSC$metric== 'Rate' &
                      CNSC$measure=='Prevalence'&
                      CNSC$sex=="Both")
CNSC_ASPR <- CNSC_ASPR[,c(3,8,9)] ###选择location year val
names(CNSC_ASPR)[3] <- 'ASPR'       #第三列命名
names(CNSC_ASPR)[1] <- 'location'   #第一列命名

### 合并SDI与ASR数据
CNSC_ASPR_SDI <- merge(CNSC_ASPR,SDI_2021,by=c('location','year'))

CNSC_ASPR_SDI$location <- factor(CNSC_ASPR_SDI$location, 
                                 levels=order_SDI$V1, 
                                 ordered=TRUE)           ## location图例按照我们的顺序排列
write.csv(CNSC_ASPR_SDI,"G+21_ASPR_SDI.csv") 

##开始作图，主变量为ASR以及SDI,图形的颜色和形状根据不同区域来调整即可
#同时以所有数据画出拟合曲线

size_breaks <- seq(min(CNSC_ASPR_SDI$year), max(CNSC_ASPR_SDI$year), by = 5)
size_labels <- size_breaks

P4 <- ggplot(CNSC_ASPR_SDI, aes(SDI,ASPR)) + 
  geom_point(aes(color = location, shape= location,size=year))+
  scale_shape_manual(values = 1:22) + 
  labs(x = "Socio-Demographic Index",  
       y = "ASPR (per 100 000") +
  scale_x_continuous(breaks = setdiff(seq(0.2, 0.9, by = 0.1), 0.2))+   
  geom_smooth(colour='black',stat = "smooth",method='loess',se=F,span=0.5)+
  scale_size_continuous(breaks = size_breaks, labels = size_labels,range = c(1, 3))+
  theme_bw()+
  labs(color = "Location",  # 将 color 图例标题改为 "Location"
       shape = "Location",     # 将 shape 图例标题改为 "Location"
       size = "Year"   )+       # 将 size 图例标题改为 "Year"
  guides(size = guide_legend(order = 1,nrow = 2,byrow = TRUE),
         color = guide_legend(order = 2),
         shape = guide_legend(order = 2,override.aes = list(size = 4)))+
  theme(plot.tag = element_text(size = 15, face = "bold", color = "black"), 
        plot.tag.position = c(0.009, 1))+
  theme(axis.text.x= element_text(size = 12))+
  theme(axis.text.y = element_text(size = 12))+
  theme(axis.title.y=element_text(margin=margin(r=10),size=12))+
  theme(axis.title.x=element_text(margin=margin(t=10),size=12))

P4

result <- cor.test(CNSC_ASPR_SDI$ASPR,CNSC_ASPR_SDI$SDI , method = "spearman")
summary(result)





