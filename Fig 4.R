library(tidyverse)
library(readxl)
library(tidyr)
library(rnaturalearth)
library(rnaturalearthdata)
library(sf)
library(mapdata)
library(ggpubr)
rm(list = ls())
df=read.csv("IBD_country.csv",header = T)
load("GBD.Rdata")
colnames(df)

labelx="Incidence"


## Filter data
dfx=df %>% filter(measure_name==labelx) %>% 
  filter(sex_name=="Both") %>% 
  filter(age_id==27) %>% 
  filter(metric_name=="Rate") %>% 
  filter(year=="2021") %>% 
  filter(cause_name=="Schizophrenia")

print(dim(dfx))

####  map for ASMR
################################################################################################
dfplot= dfx  %>% filter(location_id %in% namex$location_id ) %>% 
  select(location_id,val) %>% left_join(.,namex)
color1 <- c("#b20000", "#f06152", "#e8743c", "#f4a582", "#fddbc7",
            "#dcf2ff", "#abddff", "#76afda", "#2166ac", "#0E3462")

colorx1=color1


################################################################################################
########################
# 1.1 Prevalence
########################
# Prevalence
index="2021 ASIR per 100,000 people"
ASR=dfplot %>%  select(location_id,location,val) %>% 
  mutate(val=val/1)
df_asr=left_join(df_world,ASR)


xmin=min(na.omit(df_asr$val))
# Calculate the quantile breaks
breaks <- quantile(ASR$val, probs = seq(0, 1, length.out = 11), na.rm = TRUE)
breaks=breaks[-1]
print(breaks)
breaks100=1*breaks
# Initialize an empty vector to store the formatted breaks
formatted_breaks = vector("character", length(breaks100))
# Set the first break manually to start from 0
formatted_breaks[1] = paste(paste0(round(xmin,1)," -"), format(breaks100[1], digits = 4, nsmall = 1))
# Iterate over the breaks and format them
for (i in 2:length(breaks100)) {
  formatted_breaks[i] = paste(paste0(format(breaks100[i - 1], digits = 4, nsmall = 1)), "-",paste0( format(breaks100[i], digits = 4, nsmall = 1)))
}
# Print the formatted breaks
#print(formatted_breaks)
# Print the formatted breaks
unb=unique(breaks)
if(unb[1]==xmin){
  unb=unb[-1]
} else{
  unb=unb
}

print(formatted_breaks)
x=cut(df_asr$val, breaks = c(xmin, unb))
print(na.omit(unique(x)))
xlen=length(na.omit(unique(x)))
xstar=length(formatted_breaks)-xlen+1
formatted_breaks=formatted_breaks[xstar:length(formatted_breaks)]
# Cut break for Prevalence
df_asr = df_asr %>%
  mutate(asr = replace_na(val, -99)) %>%
  mutate(asr_cut = cut(asr, breaks = c(xmin, unb), 
                       labels = formatted_breaks)) %>% 
  filter(!is.na(asr_cut))



ggplot(df_asr %>% na.omit()) +
  geom_sf(aes(geometry = geometry, fill = asr_cut),size = 0.01, color = "black")+
  #labs(title = paste0("Age-standardized ",index," Rate (Per 100,000),both sexes in 2017")) +
  scale_fill_manual(#name="Anaemia prevalence",
    values = rev(colorx1),
    guide = guide_legend(reverse=T))+
  guides(fill = guide_legend(ncol = 2, title = index))->p

p1=p+ theme(axis.text.x = element_blank(),
            axis.ticks.x = element_blank(),
            legend.position = c(0.1, 0.1),
            legend.background = element_blank(),
            legend.key = element_blank(),
            legend.title=element_text(size=10),
            legend.text=element_text(size=10),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            panel.border = element_blank(),
            panel.background = element_blank())
p1




################################################################################################
########################
# with multiple
library(patchwork)
theme_map_sub <- theme_void() + labs(x="", y="") + theme_bw() +
  #theme(plot.background = element_rect(fill = "lightgrey", colour = NA))+
  theme(text = element_text(size = 12),  # 小地图上方文字的大小
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = 'none',
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        plot.background = element_rect(fill = "transparent"),
        plot.title = element_text(vjust = 0.01, hjust = 0.5))



#sub1 ######################    Caribbean and central America
x_location = c(-92,-59); y_location = c(7,28)    
#######################          
sub1 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Caribbean and central America') +
  theme(legend.position = "none")+
  theme_map_sub

#sub2 ######################    Caribbean and central America
x_location = c(45,55.8)
y_location = c(21,31.5)  
#######################          
sub2 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Persian Gulf') +
  theme(legend.position = "none")+
  theme_map_sub
#sub3 ######################    Caribbean and central America
x_location = c(12.5,32);y_location = c(34.5,50)  
#######################          
sub3 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Balkan Peninsula')+
  theme(legend.position = "none")+
  theme_map_sub

#sub4 ######################    Caribbean and central America
x_location = c(94.9,119.1)
y_location = c(-9.2,9)
#######################          
sub4 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Southeast Asia')+
  theme(legend.position = "none")+
  theme_map_sub

#sub5 ######################    Caribbean and central America
x_location = c(-17.8,-7)
y_location = c(6.5,15.8)
#######################          
sub5 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('West Africa')+
  theme_map_sub+
  theme(legend.position = "none", 
        plot.title = element_text(hjust = 0.5, size =10))


#sub6 ######################    Caribbean and central America
x_location = c(30.5,38.5)
y_location = c(28.4,35.9)
#######################          
sub6 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Eastern\n Mediterranean')+
  theme_map_sub+
  theme(legend.position = "none", 
        plot.title = element_text(hjust = 0.5, size =10))



#sub7 ######################    Caribbean and central America
x_location = c(4.7,27.5)
y_location = c(48,59)
#######################          
sub7 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Northern Europe')+
  theme(legend.position = "none")+
  theme_map_sub
plot1 <- (sub1 + sub2 + sub3 + sub4) + plot_layout(nrow = 1) 

plot2 <- (sub5 | sub6) / sub7 + plot_layout(height = c(2.8, 2.5)) 

plot3 <- plot1 | plot2 + plot_layout(widths = c(1,1,1,1,2)) 

px <- p1/ plot3 + plot_layout(height = c(2,1), widths = c(2,3))

px 



####EAPC地图############################
eapc_data <- read.csv("EAPC_I_country_cal.csv")
df=read.csv("IBD_country.csv",header = T)
load("GBD.Rdata")
colnames(df)
labelx="Prevalence"


## Filter data
dfx=df %>% filter(measure_name==labelx) %>% 
  filter(sex_name=="Both") %>% 
  filter(age_id==27) %>% 
  filter(metric_name=="Rate") %>% 
  filter(year=="2021") %>% 
  filter(cause_name=="Schizophrenia")

print(dim(dfx))

####  map for ASMR
################################################################################################
dfplot= dfx  %>% filter(location_id %in% namex$location_id ) %>% 
  select(location_id,val) %>% left_join(.,namex)
color1 <- c("#b20000", "#f06152", "#e8743c", "#f4a582", "#fddbc7",
            "#dcf2ff", "#abddff", "#76afda", "#2166ac", "#0E3462")

colorx1=color1


################################################################################################
########################
# 1.1 Prevalence
########################
# Prevalence
index="EAPC in ASIR,1990-2021"
ASR=dfplot %>%  select(location_id,location,val) %>% 
  mutate(val=val/1)
ASR<- left_join(ASR,eapc_data, by = "location")
df_asr=left_join(df_world,ASR)

xmax <- max(df_asr$EAPC) 
xmin=min(na.omit(df_asr$EAPC))
# Calculate the quantile breaks
breaks <- quantile(ASR$EAPC, probs = seq(0, 1, length.out = 11), na.rm = TRUE,digits = 4)
breaks <-round(breaks,3)
breaks=breaks[-1]
print(breaks)
breaks100=1*breaks
# Initialize an empty vector to store the formatted breaks
formatted_breaks = vector("character", length(breaks100))
# Set the first break manually to start from 0
formatted_breaks[1] = paste(paste0(round(xmin,3)," -"), format(breaks100[1], digits = 4, nsmall = 1))
# Iterate over the breaks and format them
for (i in 2:length(breaks100)) {
  formatted_breaks[i] = paste(paste0(format(breaks100[i-1 ], digits = 3, nsmall = 1)), "-",paste0( format(breaks100[i], digits = 3, nsmall = 1)))
}
# Print the formatted breaks
#print(formatted_breaks)
# Print the formatted breaks
unb=unique(breaks)
if(unb[1]==xmin){
  unb=unb[-1]
} else{
  unb=unb
}

print(formatted_breaks)
x=cut(df_asr$EAPC, breaks = c(xmin, unb))
print(na.omit(unique(x)))
xlen=length(na.omit(unique(x)))
xstar=length(formatted_breaks)-xlen+1
formatted_breaks=formatted_breaks[xstar:length(formatted_breaks)]
# Cut break for Prevalence
df_asr = df_asr %>%
  mutate(asr = replace_na(EAPC, -99)) %>%
  mutate(asr_cut = cut(asr, breaks = c(xmin, unb), 
                       labels = formatted_breaks)) %>% 
  filter(!is.na(asr_cut))



ggplot(df_asr %>% na.omit()) +
  geom_sf(aes(geometry = geometry, fill = asr_cut),size = 0.01, color = "black")+
  #labs(title = paste0("Age-standardized ",index," Rate (Per 100,000),both sexes in 2017")) +
  scale_fill_manual(#name="Anaemia prevalence",
    values = rev(colorx1),
    guide = guide_legend(reverse=T))+
  guides(fill = guide_legend(ncol = 2, title = index))->p

p1=p+ theme(axis.text.x = element_blank(),
            axis.ticks.x = element_blank(),
            legend.position = c(0.1, 0.1),
            legend.background = element_blank(),
            legend.key = element_blank(),
            legend.title=element_text(size=10),
            legend.text=element_text(size=10),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            panel.border = element_blank(),
            panel.background = element_blank())
p1
p1=p+ theme(axis.text.x = element_blank(),
            axis.ticks.x = element_blank(),
            legend.position = c(0.1, 0.1),
            legend.background = element_blank(),
            legend.key = element_blank(),
            legend.title=element_text(size=10),
            legend.text=element_text(size=10),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            panel.border = element_blank(),
            panel.background = element_blank())
p1




################################################################################################
########################
# with multiple
library(patchwork)
theme_map_sub <- theme_void() + labs(x="", y="") + theme_bw() +
  #theme(plot.background = element_rect(fill = "lightgrey", colour = NA))+
  theme(text = element_text(size = 12),  # 小地图上方文字的大小
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = 'none',
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        plot.background = element_rect(fill = "transparent"),
        plot.title = element_text(vjust = 0.01, hjust = 0.5))



#sub1 ######################    Caribbean and central America
x_location = c(-92,-59); y_location = c(7,28)    
#######################          
sub1 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Caribbean and central America') +
  theme(legend.position = "none")+
  theme_map_sub

#sub2 ######################    Caribbean and central America
x_location = c(45,55.8)
y_location = c(21,31.5)  
#######################          
sub2 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Persian Gulf') +
  theme(legend.position = "none")+
  theme_map_sub
#sub3 ######################    Caribbean and central America
x_location = c(12.5,32);y_location = c(34.5,50)  
#######################          
sub3 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Balkan Peninsula')+
  theme(legend.position = "none")+
  theme_map_sub

#sub4 ######################    Caribbean and central America
x_location = c(94.9,119.1)
y_location = c(-9.2,9)
#######################          
sub4 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Southeast Asia')+
  theme(legend.position = "none")+
  theme_map_sub

#sub5 ######################    Caribbean and central America
x_location = c(-17.8,-7)
y_location = c(6.5,15.8)
#######################          
sub5 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('West Africa')+
  theme_map_sub+
  theme(legend.position = "none", 
        plot.title = element_text(hjust = 0.5, size =10))


#sub6 ######################    Caribbean and central America
x_location = c(30.5,38.5)
y_location = c(28.4,35.9)
#######################          
sub6 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Eastern\n Mediterranean')+
  theme_map_sub+
  theme(legend.position = "none", 
        plot.title = element_text(hjust = 0.5, size =10))



#sub7 ######################    Caribbean and central America
x_location = c(4.7,27.5)
y_location = c(48,59)
#######################          
sub7 <- p1+
  coord_sf(xlim = x_location, ylim = y_location, expand = FALSE) +
  ggtitle('Northern Europe')+
  theme(legend.position = "none")+
  theme_map_sub
plot1 <- (sub1 + sub2 + sub3 + sub4) + plot_layout(nrow = 1) 

plot2 <- (sub5 | sub6) / sub7 + plot_layout(height = c(2.8, 2.5)) 

plot3 <- plot1 | plot2 + plot_layout(widths = c(1, 15)) 

px1 <- p1/ plot3 + plot_layout(height = c(2,1), widths = c(2,1.2))

ggarrange(px, px1, ncol = 1, nrow = 2,
          labels = c("A","B"), # 添加标签
          font.label = list(size = 30, face = "bold")) # 设置标签字体样式



ggsave("Incidence 组合.pdf",width = 12,height = 16)

