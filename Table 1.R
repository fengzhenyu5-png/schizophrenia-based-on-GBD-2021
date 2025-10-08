

setwd("D:\\experiment software\\GBD\\GBD result\\01\\02.3 table")

library(dplyr)                           
library(ggplot2)

CNSC <- read.csv('total.csv',header = T) 
CNSC <- CNSC[,c(1,3,5,7,9,13,14,15,16,17)]   #删掉cause行
#CNSC<- CNSC[ , !(names(CNSC) == "cause")] ##删除caues列

colnames(CNSC) <- c("X", "measure","location","sex","age","metric","year","val","upper","lower")
year1<- c("1990","1991","1992","1993","1994","1995","1996","1997","1998","1999",
          "2000","2001","2002","2003","2004","2005","2006","2007","2008","2009",
          "2010","2011","2012","2013","2014","2015","2016","2017","2018","2019",
          "2020","2021")
CNSC <- subset(CNSC,(CNSC$year %in% year1))         #选取1990-2021年数据





###Incidence
##数
CNSC_I_N <-subset(CNSC,CNSC$measure =='Incidence'&
                    CNSC$sex  == 'Both'&
                    CNSC$age  == 'All ages'&
                    CNSC$metric  == 'Number'&
                    CNSC$year  == '2021')

CNSC_I_N_Sex <-subset(CNSC,CNSC$measure =='Incidence'&
                        (CNSC$sex  == 'Female'|
                           CNSC$sex == 'Male') &
                        CNSC$location == 'Global'&
                        CNSC$age  == 'All ages'&
                        CNSC$metric  == 'Number'&
                        CNSC$year  == '2021')

CNSC_I_N$val <- round(CNSC_I_N$val,0)  ##保留两位小数
CNSC_I_N$lower <- round(CNSC_I_N$lower,0)
CNSC_I_N$upper <- round(CNSC_I_N$upper,0) 
CNSC_I_N$Num_I <- paste(CNSC_I_N$lower,CNSC_I_N$upper,sep = ' to ') ## 95%UI
CNSC_I_N$Num_I <- paste(CNSC_I_N$Num_I,')',sep = '')  ##95%UI
CNSC_I_N$Num_I <- paste('(',CNSC_I_N$Num_I,sep = '')  ##95%UI
CNSC_I_N$Num_I <- paste(CNSC_I_N$val,CNSC_I_N$Num_I,sep = ' ')
CNSC_I_N <- CNSC_I_N[,c(3,11)]

CNSC_I_N_Sex$val <- round(CNSC_I_N_Sex$val,0)  
CNSC_I_N_Sex$lower <- round(CNSC_I_N_Sex$lower,0)
CNSC_I_N_Sex$upper <- round(CNSC_I_N_Sex$upper,0) 
CNSC_I_N_Sex$Num_I <- paste(CNSC_I_N_Sex$lower,CNSC_I_N_Sex$upper,sep = ' to ') ## 95%UI
CNSC_I_N_Sex$Num_I <- paste(CNSC_I_N_Sex$Num_I,')',sep = '')  ##95%UI
CNSC_I_N_Sex$Num_I <- paste('(',CNSC_I_N_Sex$Num_I,sep = '')  ##95%UI
CNSC_I_N_Sex$Num_I <- paste(CNSC_I_N_Sex$val,CNSC_I_N_Sex$Num_I,sep = ' ')
CNSC_I_N_Sex <- CNSC_I_N_Sex[,c(4,11)]
colnames(CNSC_I_N_Sex)[1] ='location'

CNSC_I_N_rbind<-rbind(CNSC_I_N,CNSC_I_N_Sex)

unique(CNSC_I_N_rbind$location)

CNSC_I_N_27region2sex<- subset(CNSC_I_N_rbind,
                               (CNSC_I_N_rbind$location=='Global'|
                                  CNSC_I_N_rbind$location  == 'Female'|
                                  CNSC_I_N_rbind$location  == 'Male'|
                                  CNSC_I_N_rbind$location  == 'Low SDI'|
                                  CNSC_I_N_rbind$location  == 'Low-middle SDI'|
                                  CNSC_I_N_rbind$location  == 'Middle SDI'|
                                  CNSC_I_N_rbind$location  == 'High-middle SDI'|
                                  CNSC_I_N_rbind$location  == 'High SDI'|
                                  CNSC_I_N_rbind$location  == 'High-income Asia Pacific'|
                                  CNSC_I_N_rbind$location  == 'Central Asia'|
                                  CNSC_I_N_rbind$location  == 'Southeast Asia'|
                                  CNSC_I_N_rbind$location  == 'East Asia'|
                                  CNSC_I_N_rbind$location  == 'Central Europe'|
                                  CNSC_I_N_rbind$location  == 'Eastern Europe'|
                                  CNSC_I_N_rbind$location  == 'North Africa and Middle East'|
                                  CNSC_I_N_rbind$location  == 'Australasia'|
                                  CNSC_I_N_rbind$location  == 'Western Europe'|
                                  CNSC_I_N_rbind$location  == 'Andean Latin America'|
                                  CNSC_I_N_rbind$location  == 'Caribbean'|
                                  CNSC_I_N_rbind$location  == 'High-income North America'|
                                  CNSC_I_N_rbind$location  == 'Western Sub-Saharan Africa'|
                                  CNSC_I_N_rbind$location  == 'South Asia'|
                                  CNSC_I_N_rbind$location  == 'Oceania'|
                                  CNSC_I_N_rbind$location  == 'Central Sub-Saharan Africa'|
                                  CNSC_I_N_rbind$location  == 'Central Latin America'|
                                  CNSC_I_N_rbind$location  == 'Southern Latin America'|
                                  CNSC_I_N_rbind$location  == 'Tropical Latin America'|
                                  CNSC_I_N_rbind$location  == 'Eastern Sub-Saharan Africa'|
                                  CNSC_I_N_rbind$location  == 'Southern Sub-Saharan Africa'))
################################################################################
duplicates <- duplicated(CNSC_I_N_27region2sex)   # 查找重复的行
print(CNSC_I_N_27region2sex[duplicates, ])        # 查看哪些行是重复的
CNSC_I_N_27region2sex <- CNSC_I_N_27region2sex %>% distinct()  # 使用dplyr包删除重复行
################################################################################

CNSC_I_N_27region <- subset(CNSC_I_N_27region2sex,
                            (CNSC_I_N_27region2sex$location != 'Female'&
                               CNSC_I_N_27region2sex$location != 'Male'))


##率
CNSC_I_R <-subset(CNSC,CNSC$measure =='Incidence'&
                    CNSC$sex  == 'Both'&
                    CNSC$age  == 'Age-standardized'&
                    CNSC$metric  == 'Rate'&
                    CNSC$year  == '2021')

CNSC_I_R_Sex <-subset(CNSC,CNSC$measure =='Incidence'&
                        (CNSC$sex  == 'Female'|
                           CNSC$sex == 'Male') &
                        CNSC$location == 'Global'&
                        CNSC$age  == 'Age-standardized'&   #要检查是不是标准化率
                        CNSC$metric  == 'Rate'&
                        CNSC$year  == '2021')

CNSC_I_R$val <- round(CNSC_I_R$val,2)  
CNSC_I_R$lower <- round(CNSC_I_R$lower,2)
CNSC_I_R$upper <- round(CNSC_I_R$upper,2) 
CNSC_I_R$Rate_I <- paste(CNSC_I_R$lower,CNSC_I_R$upper,sep = ' to ') ## 95%UI
CNSC_I_R$Rate_I <- paste(CNSC_I_R$Rate_I,')',sep = '')  ##95%UI
CNSC_I_R$Rate_I <- paste('(',CNSC_I_R$Rate_I,sep = '')  ##95%UI
CNSC_I_R$Rate_I <- paste(CNSC_I_R$val,CNSC_I_R$Rate_I,sep = ' ')
CNSC_I_R <- CNSC_I_R[,c(3,11)]

CNSC_I_R_Sex$val <- round(CNSC_I_R_Sex$val,2)  
CNSC_I_R_Sex$lower <- round(CNSC_I_R_Sex$lower,2)
CNSC_I_R_Sex$upper <- round(CNSC_I_R_Sex$upper,2) 
CNSC_I_R_Sex$Rate_I <- paste(CNSC_I_R_Sex$lower,CNSC_I_R_Sex$upper,sep = ' to ') ## 95%UI
CNSC_I_R_Sex$Rate_I <- paste(CNSC_I_R_Sex$Rate_I,')',sep = '')  ##95%UI
CNSC_I_R_Sex$Rate_I <- paste('(',CNSC_I_R_Sex$Rate_I,sep = '')  ##95%UI
CNSC_I_R_Sex$Rate_I <- paste(CNSC_I_R_Sex$val,CNSC_I_R_Sex$Rate_I,sep = ' ')
CNSC_I_R_Sex <- CNSC_I_R_Sex[,c(4,11)]
colnames(CNSC_I_R_Sex)[1] ='location'

CNSC_I_R_rbind<-rbind(CNSC_I_R,CNSC_I_R_Sex)

CNSC_I_R_27region2sex<- subset(CNSC_I_R_rbind,
                               (CNSC_I_R_rbind$location=='Global'|
                                  CNSC_I_R_rbind$location  == 'Female'|
                                  CNSC_I_R_rbind$location  == 'Male'|
                                  CNSC_I_R_rbind$location  == 'Low SDI'|
                                  CNSC_I_R_rbind$location  == 'Low-middle SDI'|
                                  CNSC_I_R_rbind$location  == 'Middle SDI'|
                                  CNSC_I_R_rbind$location  == 'High-middle SDI'|
                                  CNSC_I_R_rbind$location  == 'High SDI'|
                                  CNSC_I_R_rbind$location  == 'High-income Asia Pacific'|
                                  CNSC_I_R_rbind$location  == 'Central Asia'|
                                  CNSC_I_R_rbind$location  == 'Southeast Asia'|
                                  CNSC_I_R_rbind$location  == 'East Asia'|
                                  CNSC_I_R_rbind$location  == 'Central Europe'|
                                  CNSC_I_R_rbind$location  == 'Eastern Europe'|
                                  CNSC_I_R_rbind$location  == 'North Africa and Middle East'|
                                  CNSC_I_R_rbind$location  == 'Australasia'|
                                  CNSC_I_R_rbind$location  == 'Western Europe'|
                                  CNSC_I_R_rbind$location  == 'Andean Latin America'|
                                  CNSC_I_R_rbind$location  == 'Caribbean'|
                                  CNSC_I_R_rbind$location  == 'High-income North America'|
                                  CNSC_I_R_rbind$location  == 'Western Sub-Saharan Africa'|
                                  CNSC_I_R_rbind$location  == 'South Asia'|
                                  CNSC_I_R_rbind$location  == 'Oceania'|
                                  CNSC_I_R_rbind$location  == 'Central Sub-Saharan Africa'|
                                  CNSC_I_R_rbind$location  == 'Central Latin America'|
                                  CNSC_I_R_rbind$location  == 'Southern Latin America'|
                                  CNSC_I_R_rbind$location  == 'Tropical Latin America'|
                                  CNSC_I_R_rbind$location  == 'Eastern Sub-Saharan Africa'|
                                  CNSC_I_R_rbind$location  == 'Southern Sub-Saharan Africa'))
################################################################################
######此处多出来了两组数据，按理应该为1+2+5+21=29，然而此数据为31，删掉两行重复的######
##CNSC_I_R_27region2sex <- CNSC_I_R_27region2sex[-c(18, 19), ]  
CNSC_I_R_27region2sex <- CNSC_I_R_27region2sex %>% distinct()
################################################################################

CNSC_I_R_27region <- subset(CNSC_I_R_27region2sex,
                            (CNSC_I_R_27region2sex$location != 'Female'&
                               CNSC_I_R_27region2sex$location != 'Male'))




##EAPC
EAPC_I <-subset(CNSC,(CNSC$measure =='Incidence'&
                        CNSC$metric  == 'Rate'&
                        CNSC$sex == 'Both' &
                        CNSC$age  == 'Age-standardized')) 

EAPC_I <- EAPC_I[,c(3,7,8)]   #location,year,val
unique(EAPC_I$location)

GBDregion <- CNSC_I_R_27region$location

EAPC_I_cal<- data.frame(location = GBDregion, EAPC = rep(0, times = 27), UCI = rep(0, times = 27), LCI = rep(0, times = 27))
for (i in 1:27){
  GBDregion_cal <- as.character(EAPC_I_cal[i, 1]) ##按照地区顺序逐个选择
  a <- subset(EAPC_I, EAPC_I$location == GBDregion_cal) ##提取特定地区的数据子集
  a$y <- log(a$val) ##计算Y值
  mod_simp_reg <- lm(y ~ year, data = a) ##根据EAPC计算方法，可以使用线性回归方程进行计算。
  estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1) * 100  ##根据EAPC计算方法来确定方程中的beta值，进而计算EAPC
  low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  EAPC_I_cal[i,2] <- estimate
  EAPC_I_cal[i,4] <- low
  EAPC_I_cal[i,3] <- high}

EAPC_I_cal$EAPC <- round(EAPC_I_cal$EAPC,4)  
EAPC_I_cal$LCI <- round(EAPC_I_cal$LCI,4)
EAPC_I_cal$UCI <- round(EAPC_I_cal$UCI,4) 
EAPC_I_cal$EAPC_I <- paste(EAPC_I_cal$LCI,EAPC_I_cal$UCI,sep = ' to ') ## 95%UI
EAPC_I_cal$EAPC_I <- paste(EAPC_I_cal$EAPC_I,')',sep = '')  ##95%UI
EAPC_I_cal$EAPC_I <- paste('(',EAPC_I_cal$EAPC_I,sep = '')  ##95%UI
EAPC_I_cal$EAPC_I <- paste(EAPC_I_cal$EAPC,EAPC_I_cal$EAPC_I,sep = ' ')

EAPC_I_cal <- EAPC_I_cal[,c(1,5)]


#性别的EAPC
EAPC_I_Sex <-subset(CNSC,(CNSC$measure =='Incidence'&
                            CNSC$metric  == 'Rate'&
                            (CNSC$sex == 'Male' |
                               CNSC$sex == 'Female')&
                            CNSC$location == 'Global'&
                            CNSC$age  == 'Age-standardized')) 
EAPC_I_Sex <- EAPC_I_Sex[,c(4,7,8)]

Gender <- c("Female","Male")

EAPC_I_Sex_cal<- data.frame(location = Gender, EAPC = rep(0, times = 2), UCI = rep(0, times = 2), LCI = rep(0, times = 2))
for (i in 1:2){
  Gender_cal <- as.character(EAPC_I_Sex_cal[i, 1])       ##按照性别顺序逐个选择
  a <- subset(EAPC_I_Sex, EAPC_I_Sex$sex == Gender_cal)   ##注意此处的EAPC_I_Sex$sex
  a$y <- log(a$val) ##计算Y值
  mod_simp_reg <- lm(y ~ year, data = a) ##根据EAPC计算方法，可以使用线性回归方程进行计算。
  estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1) * 100  ##根据EAPC计算方法来确定方程中的beta值，进而计算EAPC
  low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  EAPC_I_Sex_cal[i,2] <- estimate
  EAPC_I_Sex_cal[i,4] <- low
  EAPC_I_Sex_cal[i,3] <- high}

EAPC_I_Sex_cal$EAPC <- round(EAPC_I_Sex_cal$EAPC,4)  
EAPC_I_Sex_cal$LCI <- round(EAPC_I_Sex_cal$LCI,4)
EAPC_I_Sex_cal$UCI <- round(EAPC_I_Sex_cal$UCI,4) 
EAPC_I_Sex_cal$EAPC_I <- paste(EAPC_I_Sex_cal$LCI,EAPC_I_Sex_cal$UCI,sep = ' to ') ## 95%UI
EAPC_I_Sex_cal$EAPC_I <- paste(EAPC_I_Sex_cal$EAPC_I,')',sep = '')  ##95%UI
EAPC_I_Sex_cal$EAPC_I <- paste('(',EAPC_I_Sex_cal$EAPC_I,sep = '')  ##95%UI
EAPC_I_Sex_cal$EAPC_I <- paste(EAPC_I_Sex_cal$EAPC,EAPC_I_Sex_cal$EAPC_I,sep = ' ')

EAPC_I_Sex_cal <- EAPC_I_Sex_cal[,c(1,5)]

EAPC_I_cal_rbind<-rbind(EAPC_I_cal,EAPC_I_Sex_cal)





################################################################################
###Prevalence
##数
CNSC_M_N <-subset(CNSC,CNSC$measure =='Prevalence'&
                    CNSC$sex  == 'Both'&
                    CNSC$age  == 'All ages'&
                    CNSC$metric  == 'Number'&
                    CNSC$year  == '2021')
CNSC_M_N_Sex <-subset(CNSC,CNSC$measure =='Prevalence'&
                        (CNSC$sex  == 'Female'|
                           CNSC$sex == 'Male') &
                        CNSC$location == 'Global'&
                        CNSC$age  == 'All ages'&
                        CNSC$metric  == 'Number'&
                        CNSC$year  == '2021')

CNSC_M_N$val <- round(CNSC_M_N$val,0)  ##保留两位小数
CNSC_M_N$lower <- round(CNSC_M_N$lower,0)
CNSC_M_N$upper <- round(CNSC_M_N$upper,0) 
CNSC_M_N$Num_M <- paste(CNSC_M_N$lower,CNSC_M_N$upper,sep = ' to ') ## 此处更改为Num_D
CNSC_M_N$Num_M <- paste(CNSC_M_N$Num_M,')',sep = '')  ##95%UI
CNSC_M_N$Num_M <- paste('(',CNSC_M_N$Num_M,sep = '')  ##95%UI
CNSC_M_N$Num_M <- paste(CNSC_M_N$val,CNSC_M_N$Num_M,sep = ' ')
CNSC_M_N <- CNSC_M_N[,c(3,11)]

CNSC_M_N_Sex$val   <- round(CNSC_M_N_Sex$val,0)  
CNSC_M_N_Sex$lower <- round(CNSC_M_N_Sex$lower,0)
CNSC_M_N_Sex$upper <- round(CNSC_M_N_Sex$upper,0) 
CNSC_M_N_Sex$Num_M <- paste(CNSC_M_N_Sex$lower,CNSC_M_N_Sex$upper,sep = ' to ') ## 95%UI
CNSC_M_N_Sex$Num_M <- paste(CNSC_M_N_Sex$Num_M,')',sep = '')  ##95%UI
CNSC_M_N_Sex$Num_M <- paste('(',CNSC_M_N_Sex$Num_M,sep = '')  ##95%UI
CNSC_M_N_Sex$Num_M <- paste(CNSC_M_N_Sex$val,CNSC_M_N_Sex$Num_M,sep = ' ')
CNSC_M_N_Sex <- CNSC_M_N_Sex[,c(4,11)]
colnames(CNSC_M_N_Sex)[1] ='location'

CNSC_M_N_rbind<-rbind(CNSC_M_N,CNSC_M_N_Sex)

unique(CNSC_M_N_rbind$location)

CNSC_M_N_27region2sex<- subset(CNSC_M_N_rbind,
                               (CNSC_M_N_rbind$location=='Global'|
                                  CNSC_M_N_rbind$location  == 'Female'|
                                  CNSC_M_N_rbind$location  == 'Male'|
                                  CNSC_M_N_rbind$location  == 'Low SDI'|
                                  CNSC_M_N_rbind$location  == 'Low-middle SDI'|
                                  CNSC_M_N_rbind$location  == 'Middle SDI'|
                                  CNSC_M_N_rbind$location  == 'High-middle SDI'|
                                  CNSC_M_N_rbind$location  == 'High SDI'|
                                  CNSC_M_N_rbind$location  == 'High-income Asia Pacific'|
                                  CNSC_M_N_rbind$location  == 'Central Asia'|
                                  CNSC_M_N_rbind$location  == 'Southeast Asia'|
                                  CNSC_M_N_rbind$location  == 'East Asia'|
                                  CNSC_M_N_rbind$location  == 'Central Europe'|
                                  CNSC_M_N_rbind$location  == 'Eastern Europe'|
                                  CNSC_M_N_rbind$location  == 'North Africa and Middle East'|
                                  CNSC_M_N_rbind$location  == 'Australasia'|
                                  CNSC_M_N_rbind$location  == 'Western Europe'|
                                  CNSC_M_N_rbind$location  == 'Andean Latin America'|
                                  CNSC_M_N_rbind$location  == 'Caribbean'|
                                  CNSC_M_N_rbind$location  == 'High-income North America'|
                                  CNSC_M_N_rbind$location  == 'Western Sub-Saharan Africa'|
                                  CNSC_M_N_rbind$location  == 'South Asia'|
                                  CNSC_M_N_rbind$location  == 'Oceania'|
                                  CNSC_M_N_rbind$location  == 'Central Sub-Saharan Africa'|
                                  CNSC_M_N_rbind$location  == 'Central Latin America'|
                                  CNSC_M_N_rbind$location  == 'Southern Latin America'|
                                  CNSC_M_N_rbind$location  == 'Tropical Latin America'|
                                  CNSC_M_N_rbind$location  == 'Eastern Sub-Saharan Africa'|
                                  CNSC_M_N_rbind$location  == 'Southern Sub-Saharan Africa'))

CNSC_M_N_27region2sex <- CNSC_M_N_27region2sex %>% distinct()  # 使用dplyr包删除重复行

CNSC_M_N_27region <- subset(CNSC_M_N_27region2sex,
                            (CNSC_M_N_27region2sex$location != 'Female'&
                               CNSC_M_N_27region2sex$location != 'Male'))


##率
CNSC_M_R <-subset(CNSC,CNSC$measure =='Prevalence'&
                    CNSC$sex  == 'Both'&
                    CNSC$age  == 'Age-standardized'&
                    CNSC$metric  == 'Rate'&
                    CNSC$year  == '2021')

CNSC_M_R_Sex <-subset(CNSC,CNSC$measure =='Prevalence'&
                        (CNSC$sex  == 'Female'|
                           CNSC$sex == 'Male') &
                        CNSC$location == 'Global'&
                        CNSC$age  == 'Age-standardized'&   #要检查是不是标准化率
                        CNSC$metric  == 'Rate'&
                        CNSC$year  == '2021')

CNSC_M_R$val <- round(CNSC_M_R$val,2)  
CNSC_M_R$lower <- round(CNSC_M_R$lower,2)
CNSC_M_R$upper <- round(CNSC_M_R$upper,2) 
CNSC_M_R$Rate_M <- paste(CNSC_M_R$lower,CNSC_M_R$upper,sep = ' to ') ## 该Rate_D
CNSC_M_R$Rate_M <- paste(CNSC_M_R$Rate_M,')',sep = '')  ##95%UI
CNSC_M_R$Rate_M <- paste('(',CNSC_M_R$Rate_M,sep = '')  ##95%UI
CNSC_M_R$Rate_M <- paste(CNSC_M_R$val,CNSC_M_R$Rate_M,sep = ' ')
CNSC_M_R <- CNSC_M_R[,c(3,11)]

CNSC_M_R_Sex$val <- round(CNSC_M_R_Sex$val,2)  
CNSC_M_R_Sex$lower <- round(CNSC_M_R_Sex$lower,2)
CNSC_M_R_Sex$upper <- round(CNSC_M_R_Sex$upper,2) 
CNSC_M_R_Sex$Rate_M <- paste(CNSC_M_R_Sex$lower,CNSC_M_R_Sex$upper,sep = ' to ') ## 95%UI
CNSC_M_R_Sex$Rate_M <- paste(CNSC_M_R_Sex$Rate_M,')',sep = '')  ##95%UI
CNSC_M_R_Sex$Rate_M <- paste('(',CNSC_M_R_Sex$Rate_M,sep = '')  ##95%UI
CNSC_M_R_Sex$Rate_M <- paste(CNSC_M_R_Sex$val,CNSC_M_R_Sex$Rate_M,sep = ' ')
CNSC_M_R_Sex <- CNSC_M_R_Sex[,c(4,11)]
colnames(CNSC_M_R_Sex)[1] ='location'

CNSC_M_R_rbind<-rbind(CNSC_M_R,CNSC_M_R_Sex)

CNSC_M_R_27region2sex<- subset(CNSC_M_R_rbind,
                               (CNSC_M_R_rbind$location=='Global'|
                                  CNSC_M_R_rbind$location  == 'Female'|
                                  CNSC_M_R_rbind$location  == 'Male'|
                                  CNSC_M_R_rbind$location  == 'Low SDI'|
                                  CNSC_M_R_rbind$location  == 'Low-middle SDI'|
                                  CNSC_M_R_rbind$location  == 'Middle SDI'|
                                  CNSC_M_R_rbind$location  == 'High-middle SDI'|
                                  CNSC_M_R_rbind$location  == 'High SDI'|
                                  CNSC_M_R_rbind$location  == 'High-income Asia Pacific'|
                                  CNSC_M_R_rbind$location  == 'Central Asia'|
                                  CNSC_M_R_rbind$location  == 'Southeast Asia'|
                                  CNSC_M_R_rbind$location  == 'East Asia'|
                                  CNSC_M_R_rbind$location  == 'Central Europe'|
                                  CNSC_M_R_rbind$location  == 'Eastern Europe'|
                                  CNSC_M_R_rbind$location  == 'North Africa and Middle East'|
                                  CNSC_M_R_rbind$location  == 'Australasia'|
                                  CNSC_M_R_rbind$location  == 'Western Europe'|
                                  CNSC_M_R_rbind$location  == 'Andean Latin America'|
                                  CNSC_M_R_rbind$location  == 'Caribbean'|
                                  CNSC_M_R_rbind$location  == 'High-income North America'|
                                  CNSC_M_R_rbind$location  == 'Western Sub-Saharan Africa'|
                                  CNSC_M_R_rbind$location  == 'South Asia'|
                                  CNSC_M_R_rbind$location  == 'Oceania'|
                                  CNSC_M_R_rbind$location  == 'Central Sub-Saharan Africa'|
                                  CNSC_M_R_rbind$location  == 'Central Latin America'|
                                  CNSC_M_R_rbind$location  == 'Southern Latin America'|
                                  CNSC_M_R_rbind$location  == 'Tropical Latin America'|
                                  CNSC_M_R_rbind$location  == 'Eastern Sub-Saharan Africa'|
                                  CNSC_M_R_rbind$location  == 'Southern Sub-Saharan Africa'))
CNSC_M_R_27region2sex <- CNSC_M_R_27region2sex %>% distinct() 
CNSC_M_R_27region <- subset(CNSC_M_R_27region2sex,
                            (CNSC_M_R_27region2sex$location != 'Female'&
                               CNSC_M_R_27region2sex$location != 'Male'))


##EAPC_M
EAPC_M <-subset(CNSC,(CNSC$measure =='Prevalence'&
                        CNSC$metric  == 'Rate'&
                        CNSC$sex == 'Both' &
                        CNSC$age  == 'Age-standardized')) 

EAPC_M <- EAPC_M[,c(3,7,8)]

EAPC_M_cal<- data.frame(location = GBDregion, EAPC = rep(0, times = 27), UCI = rep(0, times = 27), LCI = rep(0, times = 27))
for (i in 1:27){
  GBDregion_cal <- as.character(EAPC_M_cal[i, 1])
  a <- subset(EAPC_M, EAPC_M$location == GBDregion_cal)  ####EAPC_M更改
  a$y <- log(a$val) ##计算Y值
  mod_simp_reg <- lm(y ~ year, data = a) 
  estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1) * 100  ########estimate改角标
  low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  EAPC_M_cal[i,2] <- estimate
  EAPC_M_cal[i,4] <- low
  EAPC_M_cal[i,3] <- high}

EAPC_M_cal$EAPC <- round(EAPC_M_cal$EAPC,4)  
EAPC_M_cal$LCI <- round(EAPC_M_cal$LCI,4)
EAPC_M_cal$UCI <- round(EAPC_M_cal$UCI,4) 
EAPC_M_cal$EAPC_M <- paste(EAPC_M_cal$LCI,EAPC_M_cal$UCI,sep = ' to ') ## 95%UI
EAPC_M_cal$EAPC_M <- paste(EAPC_M_cal$EAPC_M,')',sep = '')  ##95%UI
EAPC_M_cal$EAPC_M <- paste('(',EAPC_M_cal$EAPC_M,sep = '')  ##95%UI
EAPC_M_cal$EAPC_M <- paste(EAPC_M_cal$EAPC,EAPC_M_cal$EAPC_M,sep = ' ')

EAPC_M_cal <- EAPC_M_cal[,c(1,5)]

#性别的EAPC
EAPC_M_Sex <-subset(CNSC,(CNSC$measure =='Prevalence'&
                            CNSC$metric  == 'Rate'&
                            (CNSC$sex == 'Male' |
                               CNSC$sex == 'Female')&
                            CNSC$location == 'Global'&
                            CNSC$age  == 'Age-standardized')) 
EAPC_M_Sex <- EAPC_M_Sex[,c(4,7,8)]


EAPC_M_Sex_cal<- data.frame(location = Gender, EAPC = rep(0, times = 2), UCI = rep(0, times = 2), LCI = rep(0, times = 2))
for (i in 1:2){
  Gender_cal <- as.character(EAPC_M_Sex_cal[i, 1])       ##按照性别顺序逐个选择
  a <- subset(EAPC_M_Sex, EAPC_M_Sex$sex == Gender_cal)   ##注意此处的EAPC_I_Sex$sex
  a$y <- log(a$val) ##计算Y值
  mod_simp_reg <- lm(y ~ year, data = a) ##根据EAPC计算方法，可以使用线性回归方程进行计算。
  estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1) * 100  ##根据EAPC计算方法来确定方程中的beta值，进而计算EAPC
  low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  EAPC_M_Sex_cal[i,2] <- estimate
  EAPC_M_Sex_cal[i,4] <- low
  EAPC_M_Sex_cal[i,3] <- high}

EAPC_M_Sex_cal$EAPC <- round(EAPC_M_Sex_cal$EAPC,4)  
EAPC_M_Sex_cal$LCI <- round(EAPC_M_Sex_cal$LCI,4)
EAPC_M_Sex_cal$UCI <- round(EAPC_M_Sex_cal$UCI,4) 
EAPC_M_Sex_cal$EAPC_M <- paste(EAPC_M_Sex_cal$LCI,EAPC_M_Sex_cal$UCI,sep = ' to ') ## 95%UI
EAPC_M_Sex_cal$EAPC_M <- paste(EAPC_M_Sex_cal$EAPC_M,')',sep = '')  ##95%UI
EAPC_M_Sex_cal$EAPC_M <- paste('(',EAPC_M_Sex_cal$EAPC_M,sep = '')  ##95%UI
EAPC_M_Sex_cal$EAPC_M <- paste(EAPC_M_Sex_cal$EAPC,EAPC_M_Sex_cal$EAPC_M,sep = ' ')

EAPC_M_Sex_cal <- EAPC_M_Sex_cal[,c(1,5)]

EAPC_M_cal_rbind<-rbind(EAPC_M_cal,EAPC_M_Sex_cal)

################################################################################
###DALYs (Disability-Adjusted Life Years)
##数
CNSC_D_N <-subset(CNSC,CNSC$measure =='DALYs (Disability-Adjusted Life Years)'&
                    CNSC$sex  == 'Both'&
                    CNSC$age  == 'All ages'&
                    CNSC$metric  == 'Number'&
                    CNSC$year  == '2021')
CNSC_D_N_Sex <-subset(CNSC,CNSC$measure =='DALYs (Disability-Adjusted Life Years)'&
                        (CNSC$sex  == 'Female'|
                           CNSC$sex == 'Male') &
                        CNSC$location == 'Global'&
                        CNSC$age  == 'All ages'&
                        CNSC$metric  == 'Number'&
                        CNSC$year  == '2021')

CNSC_D_N$val <- round(CNSC_D_N$val,0)  ##保留两位小数
CNSC_D_N$lower <- round(CNSC_D_N$lower,0)
CNSC_D_N$upper <- round(CNSC_D_N$upper,0) 
CNSC_D_N$Num_D <- paste(CNSC_D_N$lower,CNSC_D_N$upper,sep = ' to ') ## 此处更改为Num_D
CNSC_D_N$Num_D <- paste(CNSC_D_N$Num_D,')',sep = '')  ##95%UI
CNSC_D_N$Num_D <- paste('(',CNSC_D_N$Num_D,sep = '')  ##95%UI
CNSC_D_N$Num_D <- paste(CNSC_D_N$val,CNSC_D_N$Num_D,sep = ' ')
CNSC_D_N <- CNSC_D_N[,c(3,11)]

CNSC_D_N_Sex$val   <- round(CNSC_D_N_Sex$val,0)  
CNSC_D_N_Sex$lower <- round(CNSC_D_N_Sex$lower,0)
CNSC_D_N_Sex$upper <- round(CNSC_D_N_Sex$upper,0) 
CNSC_D_N_Sex$Num_D <- paste(CNSC_D_N_Sex$lower,CNSC_D_N_Sex$upper,sep = ' to ') ## 95%UI
CNSC_D_N_Sex$Num_D <- paste(CNSC_D_N_Sex$Num_D,')',sep = '')  ##95%UI
CNSC_D_N_Sex$Num_D <- paste('(',CNSC_D_N_Sex$Num_D,sep = '')  ##95%UI
CNSC_D_N_Sex$Num_D <- paste(CNSC_D_N_Sex$val,CNSC_D_N_Sex$Num_D,sep = ' ')
CNSC_D_N_Sex <- CNSC_D_N_Sex[,c(4,11)]
colnames(CNSC_D_N_Sex)[1] ='location'

CNSC_D_N_rbind<-rbind(CNSC_D_N,CNSC_D_N_Sex)

unique(CNSC_D_N_rbind$location)

CNSC_D_N_27region2sex<- subset(CNSC_D_N_rbind,
                               (CNSC_D_N_rbind$location=='Global'|
                                  CNSC_D_N_rbind$location  == 'Female'|
                                  CNSC_D_N_rbind$location  == 'Male'|
                                  CNSC_D_N_rbind$location  == 'Low SDI'|
                                  CNSC_D_N_rbind$location  == 'Low-middle SDI'|
                                  CNSC_D_N_rbind$location  == 'Middle SDI'|
                                  CNSC_D_N_rbind$location  == 'High-middle SDI'|
                                  CNSC_D_N_rbind$location  == 'High SDI'|
                                  CNSC_D_N_rbind$location  == 'High-income Asia Pacific'|
                                  CNSC_D_N_rbind$location  == 'Central Asia'|
                                  CNSC_D_N_rbind$location  == 'Southeast Asia'|
                                  CNSC_D_N_rbind$location  == 'East Asia'|
                                  CNSC_D_N_rbind$location  == 'Central Europe'|
                                  CNSC_D_N_rbind$location  == 'Eastern Europe'|
                                  CNSC_D_N_rbind$location  == 'North Africa and Middle East'|
                                  CNSC_D_N_rbind$location  == 'Australasia'|
                                  CNSC_D_N_rbind$location  == 'Western Europe'|
                                  CNSC_D_N_rbind$location  == 'Andean Latin America'|
                                  CNSC_D_N_rbind$location  == 'Caribbean'|
                                  CNSC_D_N_rbind$location  == 'High-income North America'|
                                  CNSC_D_N_rbind$location  == 'Western Sub-Saharan Africa'|
                                  CNSC_D_N_rbind$location  == 'South Asia'|
                                  CNSC_D_N_rbind$location  == 'Oceania'|
                                  CNSC_D_N_rbind$location  == 'Central Sub-Saharan Africa'|
                                  CNSC_D_N_rbind$location  == 'Central Latin America'|
                                  CNSC_D_N_rbind$location  == 'Southern Latin America'|
                                  CNSC_D_N_rbind$location  == 'Tropical Latin America'|
                                  CNSC_D_N_rbind$location  == 'Eastern Sub-Saharan Africa'|
                                  CNSC_D_N_rbind$location  == 'Southern Sub-Saharan Africa'))

CNSC_D_N_27region2sex <- CNSC_D_N_27region2sex %>% distinct()  # 使用dplyr包删除重复行

CNSC_D_N_27region <- subset(CNSC_D_N_27region2sex,
                            (CNSC_D_N_27region2sex$location != 'Female'&
                               CNSC_D_N_27region2sex$location != 'Male'))


##率
CNSC_D_R <-subset(CNSC,CNSC$measure =='DALYs (Disability-Adjusted Life Years)'&
                    CNSC$sex  == 'Both'&
                    CNSC$age  == 'Age-standardized'&
                    CNSC$metric  == 'Rate'&
                    CNSC$year  == '2021')

CNSC_D_R_Sex <-subset(CNSC,CNSC$measure =='DALYs (Disability-Adjusted Life Years)'&
                        (CNSC$sex  == 'Female'|
                           CNSC$sex == 'Male') &
                        CNSC$location == 'Global'&
                        CNSC$age  == 'Age-standardized'&   #要检查是不是标准化率
                        CNSC$metric  == 'Rate'&
                        CNSC$year  == '2021')

CNSC_D_R$val <- round(CNSC_D_R$val,2)  
CNSC_D_R$lower <- round(CNSC_D_R$lower,2)
CNSC_D_R$upper <- round(CNSC_D_R$upper,2) 
CNSC_D_R$Rate_D <- paste(CNSC_D_R$lower,CNSC_D_R$upper,sep = ' to ') ## 该Rate_D
CNSC_D_R$Rate_D <- paste(CNSC_D_R$Rate_D,')',sep = '')  ##95%UI
CNSC_D_R$Rate_D <- paste('(',CNSC_D_R$Rate_D,sep = '')  ##95%UI
CNSC_D_R$Rate_D <- paste(CNSC_D_R$val,CNSC_D_R$Rate_D,sep = ' ')
CNSC_D_R <- CNSC_D_R[,c(3,11)]

CNSC_D_R_Sex$val <- round(CNSC_D_R_Sex$val,2)  
CNSC_D_R_Sex$lower <- round(CNSC_D_R_Sex$lower,2)
CNSC_D_R_Sex$upper <- round(CNSC_D_R_Sex$upper,2) 
CNSC_D_R_Sex$Rate_D <- paste(CNSC_D_R_Sex$lower,CNSC_D_R_Sex$upper,sep = ' to ') ## 95%UI
CNSC_D_R_Sex$Rate_D <- paste(CNSC_D_R_Sex$Rate_D,')',sep = '')  ##95%UI
CNSC_D_R_Sex$Rate_D <- paste('(',CNSC_D_R_Sex$Rate_D,sep = '')  ##95%UI
CNSC_D_R_Sex$Rate_D <- paste(CNSC_D_R_Sex$val,CNSC_D_R_Sex$Rate_D,sep = ' ')
CNSC_D_R_Sex <- CNSC_D_R_Sex[,c(4,11)]
colnames(CNSC_D_R_Sex)[1] ='location'

CNSC_D_R_rbind<-rbind(CNSC_D_R,CNSC_D_R_Sex)

CNSC_D_R_27region2sex<- subset(CNSC_D_R_rbind,
                               (CNSC_D_R_rbind$location=='Global'|
                                  CNSC_D_R_rbind$location  == 'Female'|
                                  CNSC_D_R_rbind$location  == 'Male'|
                                  CNSC_D_R_rbind$location  == 'Low SDI'|
                                  CNSC_D_R_rbind$location  == 'Low-middle SDI'|
                                  CNSC_D_R_rbind$location  == 'Middle SDI'|
                                  CNSC_D_R_rbind$location  == 'High-middle SDI'|
                                  CNSC_D_R_rbind$location  == 'High SDI'|
                                  CNSC_D_R_rbind$location  == 'High-income Asia Pacific'|
                                  CNSC_D_R_rbind$location  == 'Central Asia'|
                                  CNSC_D_R_rbind$location  == 'Southeast Asia'|
                                  CNSC_D_R_rbind$location  == 'East Asia'|
                                  CNSC_D_R_rbind$location  == 'Central Europe'|
                                  CNSC_D_R_rbind$location  == 'Eastern Europe'|
                                  CNSC_D_R_rbind$location  == 'North Africa and Middle East'|
                                  CNSC_D_R_rbind$location  == 'Australasia'|
                                  CNSC_D_R_rbind$location  == 'Western Europe'|
                                  CNSC_D_R_rbind$location  == 'Andean Latin America'|
                                  CNSC_D_R_rbind$location  == 'Caribbean'|
                                  CNSC_D_R_rbind$location  == 'High-income North America'|
                                  CNSC_D_R_rbind$location  == 'Western Sub-Saharan Africa'|
                                  CNSC_D_R_rbind$location  == 'South Asia'|
                                  CNSC_D_R_rbind$location  == 'Oceania'|
                                  CNSC_D_R_rbind$location  == 'Central Sub-Saharan Africa'|
                                  CNSC_D_R_rbind$location  == 'Central Latin America'|
                                  CNSC_D_R_rbind$location  == 'Southern Latin America'|
                                  CNSC_D_R_rbind$location  == 'Tropical Latin America'|
                                  CNSC_D_R_rbind$location  == 'Eastern Sub-Saharan Africa'|
                                  CNSC_D_R_rbind$location  == 'Southern Sub-Saharan Africa'))
CNSC_D_R_27region2sex <- CNSC_D_R_27region2sex %>% distinct() 
CNSC_D_R_27region <- subset(CNSC_D_R_27region2sex,
                            (CNSC_D_R_27region2sex$location != 'Female'&
                               CNSC_D_R_27region2sex$location != 'Male'))

##EAPC_D
EAPC_D <-subset(CNSC,(CNSC$measure =='DALYs (Disability-Adjusted Life Years)'&
                        CNSC$metric  == 'Rate'&
                        CNSC$sex == 'Both' &
                        CNSC$age  == 'Age-standardized')) 

EAPC_D <- EAPC_D[,c(3,7,8)]

EAPC_D_cal<- data.frame(location = GBDregion, EAPC = rep(0, times = 27), UCI = rep(0, times = 27), LCI = rep(0, times = 27))
for (i in 1:27){
  GBDregion_cal <- as.character(EAPC_D_cal[i, 1])
  a <- subset(EAPC_D, EAPC_D$location == GBDregion_cal)  ####EAPC_M更改
  a$y <- log(a$val) ##计算Y值
  mod_simp_reg <- lm(y ~ year, data = a) 
  estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1) * 100  ########estimate改角标
  low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  EAPC_D_cal[i,2] <- estimate
  EAPC_D_cal[i,4] <- low
  EAPC_D_cal[i,3] <- high}

EAPC_D_cal$EAPC <- round(EAPC_D_cal$EAPC,4)  
EAPC_D_cal$LCI <- round(EAPC_D_cal$LCI,4)
EAPC_D_cal$UCI <- round(EAPC_D_cal$UCI,4) 
EAPC_D_cal$EAPC_D <- paste(EAPC_D_cal$LCI,EAPC_D_cal$UCI,sep = ' to ') ## 95%UI
EAPC_D_cal$EAPC_D <- paste(EAPC_D_cal$EAPC_D,')',sep = '')  ##95%UI
EAPC_D_cal$EAPC_D <- paste('(',EAPC_D_cal$EAPC_D,sep = '')  ##95%UI
EAPC_D_cal$EAPC_D <- paste(EAPC_D_cal$EAPC,EAPC_D_cal$EAPC_D,sep = ' ')

EAPC_D_cal <- EAPC_D_cal[,c(1,5)]

#性别的EAPC
EAPC_D_Sex <-subset(CNSC,(CNSC$measure =='DALYs (Disability-Adjusted Life Years)'&
                            CNSC$metric  == 'Rate'&
                            (CNSC$sex == 'Male' |
                               CNSC$sex == 'Female')&
                            CNSC$location == 'Global'&
                            CNSC$age  == 'Age-standardized')) 
EAPC_D_Sex <- EAPC_D_Sex[,c(4,7,8)]


EAPC_D_Sex_cal<- data.frame(location = Gender, EAPC = rep(0, times = 2), UCI = rep(0, times = 2), LCI = rep(0, times = 2))
for (i in 1:2){
  Gender_cal <- as.character(EAPC_D_Sex_cal[i, 1])       ##按照性别顺序逐个选择
  a <- subset(EAPC_D_Sex, EAPC_D_Sex$sex == Gender_cal)   ##注意此处的EAPC_I_Sex$sex
  a$y <- log(a$val) ##计算Y值
  mod_simp_reg <- lm(y ~ year, data = a) ##根据EAPC计算方法，可以使用线性回归方程进行计算。
  estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1) * 100  ##根据EAPC计算方法来确定方程中的beta值，进而计算EAPC
  low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1) * 100
  EAPC_D_Sex_cal[i,2] <- estimate
  EAPC_D_Sex_cal[i,4] <- low
  EAPC_D_Sex_cal[i,3] <- high}

EAPC_D_Sex_cal$EAPC <- round(EAPC_D_Sex_cal$EAPC,4)  
EAPC_D_Sex_cal$LCI <- round(EAPC_D_Sex_cal$LCI,4)
EAPC_D_Sex_cal$UCI <- round(EAPC_D_Sex_cal$UCI,4) 
EAPC_D_Sex_cal$EAPC_D <- paste(EAPC_D_Sex_cal$LCI,EAPC_D_Sex_cal$UCI,sep = ' to ') ## 95%UI
EAPC_D_Sex_cal$EAPC_D <- paste(EAPC_D_Sex_cal$EAPC_D,')',sep = '')  ##95%UI
EAPC_D_Sex_cal$EAPC_D <- paste('(',EAPC_D_Sex_cal$EAPC_D,sep = '')  ##95%UI
EAPC_D_Sex_cal$EAPC_D <- paste(EAPC_D_Sex_cal$EAPC,EAPC_D_Sex_cal$EAPC_D,sep = ' ')

EAPC_D_Sex_cal <- EAPC_D_Sex_cal[,c(1,5)]

EAPC_D_cal_rbind<-rbind(EAPC_D_cal,EAPC_D_Sex_cal)


#################################################################################
#合并表格
Incidence <- merge(CNSC_I_N_27region2sex,CNSC_I_R_27region2sex,by='location')
Incidence <- merge(Incidence,EAPC_I_cal_rbind,by='location')
Mortality <- merge(CNSC_M_N_27region2sex,CNSC_M_R_27region2sex,by='location')
Mortality <- merge(Mortality,EAPC_M_cal_rbind,by='location')
DALYs     <- merge(CNSC_D_N_27region2sex,CNSC_D_R_27region2sex,by='location')
DALYs     <- merge(DALYs,EAPC_D_cal_rbind,by='location')
table1    <- merge(Incidence,Mortality,by='location')
table1    <- merge(table1,DALYs,by='location')

#location排序
location_order <- c("Global",
                    "Female","Male",
                    "High SDI","High-middle SDI","Middle SDI","Low-middle SDI","Low SDI",
                    "Andean Latin America","Australasia",
                    "Caribbean","Central Asia","Central Europe","Central Latin America","Central Sub-Saharan Africa",
                    "East Asia","Eastern Europe","Eastern Sub-Saharan Africa",
                    "High-income Asia Pacific","High-income North America",
                    "North Africa and Middle East",
                    "Oceania","South Asia",
                    "Southeast Asia","Southern Latin America","Southern Sub-Saharan Africa",
                    "Tropical Latin America",
                    "Western Europe","Western Sub-Saharan Africa")

table1$location <-factor(table1$location, levels = location_order)     #因子化+排序

table1 <- table1 %>% arrange(location)  #########!!!!!!!!!!按照自定义的顺序排序

write.csv(table1,"table1.csv")

unique(table1$location)

################################################################################
#制作三线表
library(tidyr)
library(flextable)
library(data.table)
library(officer)
library(magrittr)

table2 <-rbind(table1,list('Sex','','','','','','','','',''),
               list('SDI quintiles','','','','','','','','',''),
               list('GBD regions','','','','','','','','',''))

location_order2 <- c("Global",
                     "Sex","Female","Male",
                     "SDI quintiles","High SDI","High-middle SDI","Middle SDI","Low-middle SDI","Low SDI",
                     "GBD regions","Andean Latin America","Australasia",
                     "Caribbean","Central Asia","Central Europe","Central Latin America","Central Sub-Saharan Africa",
                     "East Asia","Eastern Europe","Eastern Sub-Saharan Africa",
                     "High-income Asia Pacific","High-income North America",
                     "North Africa and Middle East",
                     "Oceania","South Asia",
                     "Southeast Asia","Southern Latin America","Southern Sub-Saharan Africa",
                     "Tropical Latin America",
                     "Western Europe","Western Sub-Saharan Africa")

table2$location <-factor(table2$location, levels = location_order2)     #因子化+排序

table2 <- table2 %>% arrange(location)

table <- flextable(table2)

table <- table %>%
  padding(i =3:4, j = 1, padding.left = 16) %>%# 缩进
  padding(i = 6:10, j = 1, padding.left = 16) %>%  
  padding(i = 12:32, j = 1, padding.left = 16) %>% 
  bold(i = c(1,2,5,11), j = 1) %>%
  set_header_labels(
    location = "",
    Num_I  = "2021 counts",
    Rate_I = "2021 ASR per 100,000 people",
    EAPC_I = "EAPC in ASR, 1990-2021",            #EAPC（Estimated Average Percentage Change）
    Num_M  = "2021 counts",
    Rate_M = "2021 ASR per 100,000 people",
    EAPC_M = "EAPC in ASR, 1990-2021",
    Num_D  = "2021 counts",
    Rate_D = "2021 ASR per 100,000 people",
    EAPC_D = "EAPC in ASR, 1990-2021")%>%
  add_header_row(
    top = TRUE,
    values = c("",
               "Incidence(95% UI)",
               "",
               "",
               "Deaths(95% UI)",
               "",
               "",
               "DALYs(95% UI)",
               "",
               "")) %>% 
  merge_at(i=1,j=2:4,part="header") %>%
  merge_at(i=1,j=5:7,part="header") %>%
  merge_at(i=1,j=8:10,part="header") %>%
  bold(part = "header") %>%                        #列名+表头加粗
  valign(part = "body", valign = "top") %>%  # 表格内容顶部对齐
  valign(part = "header", valign = "top")  # 表头顶部对齐

table <- table %>%      #重新画三线表
  border_remove() %>%
  border(i = 1, border.top = fp_border(width = 1.5, color = "black"), part = "header") %>%
  border(i = 2, border.bottom = fp_border(width = 1, color = "black"), part = "header") %>%
  border(i = nrow(table2), border.bottom = fp_border(width = 1.5, color = "black"), part = "body")  


table <- table %>%     #分组表头划线
  border(i=2,j=2:4, part = "header",border.top = fp_border(width = 1))%>%
  border(i=2,j=5:7, part = "header",border.top = fp_border(width = 1))%>%
  border(i=2,j=8:10, part = "header",border.top = fp_border(width = 1))

table <- table %>%   #添加标题
  set_caption(caption = "Table 1 Counts and age-standardized incidence, deaths, and DALYs rates of CNS cancer in 2021, and their estimated average percentage change in ASR form 1990 to 2021, by sex, SDI quintile, and GBD region",
              align_with_table = TRUE)

table <- table %>%   #更改字体大小
  fontsize(part = "header", size = 10) %>%  # 表头和列名字体大小
  fontsize(j = 1, size = 8, part = "body") %>%  # 第一列（行名）字体大小
  fontsize(part = "body", size = 8)

table <- table %>%   #减小行间距
  padding(padding.top = 1, padding.bottom = 1, part = "body")

table <- table %>%   #添加尾注
  add_footer_row(values ="Data in parentheses are 95% uncertainty interval.
                 CNS cancer, head and central nervous system cancer; ASR, age-standardized rate; DALYs, disability-adjusted life years; GBD, Global Burden of Disease; SDI, Socio-Demographic Index; UI, uncertainty intervaL.",
                 colwidths = 10) %>%
  fontsize(part = "footer", size = 8) %>%
  align(align = "left", part = "footer")

####此处未完工
table <- table %>%     #按理说下述width值，加一起应该小于等于10，但是好难调，看后续是否把保存两位小数改为一位！！！
  width(j=1, width = 1.74) %>% 
  width(j=c(2,5,8), width = 1.5) %>% 
  width(j=c(3,6,9), width = 1.3) %>%
  width(j=c(4,7,10), width = 1.2)

print(table)


doc <- read_docx() %>%  # 创建一个空 Word 文档
  body_add_flextable(table) %>%  # 添加表格
  body_end_section_continuous() %>%  # 结束当前节
  body_add_break() %>%  # 添加分页符
  body_add_flextable(table) %>%  # 再次添加表格（可选）
  # 设置页面为横向 A4 格式
  body_end_section_landscape() %>%  # 设置为横向
  body_set_default_section(
    prop_section(
      page_size = page_size(width = 11.69, height = 8.27),  # A4 横向尺寸（宽11.69英寸，高8.27英寸）
      page_margins = page_mar(top = 1, bottom = 1, left = 0.5, right = 0.5)  # 设置页边距
    )
  )

# 保存 Word 文档
print(doc, target = "table试.docx")

