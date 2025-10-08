

###数据在另一个文件夹中,给他设定一个别的路径####
path = "C:\\Users\\fengz\\Desktop\\精神分裂症GBD\\00原始数据\\历年"
fileName = dir(path)
fileName
newdata<-data.frame()
for(k in 1:length(fileName)){
  data = read.csv(file = paste(path,fileName[k],sep = "\\"),
                  header = T,stringsAsFactors = F)
  newdata=rbind(newdata,data)
}
write.csv(newdata,"total.csv")

unique(newdata$location_name)###查看newdata数据中的location_name的内容,同时unique()会进行去重

####全球数据：
IBD_Global<-subset(newdata,newdata$location_name  == 'Global') ###挑选子集
write.csv(IBD_Global,"IBD_Global.csv")
####7个超级地区+全球数据
IBD_super_region <-subset(newdata,(newdata$location_name  == 'Central Europe, Eastern Europe, and Central Asia'|
                                 newdata$location_name  == 'High-income'|
                                   newdata$location_name  == 'Latin America and Caribbean'|
                                   newdata$location_name  == 'North Africa and Middle East'|
                                   newdata$location_name  == 'South Asia'|
                                   newdata$location_name  == 'Southeast Asia, East Asia, and Oceania'|
                                   newdata$location_name  == 'Sub-Saharan Africa'|
                                   newdata$location_name  == 'Global' ))

unique(IBD_super_region$location_name)###检查

write.csv(IBD_super_region,"IBD_super_region.csv")

#####21个地区
IBD_region <-subset(newdata,(newdata$location_name  == 'High-income Asia Pacific'|
                                     newdata$location_name  == 'Central Asia'|
                                     newdata$location_name  == 'Southeast Asia'|
                                     newdata$location_name  == 'East Asia'|
                                     newdata$location_name  == 'Central Europe'|
                                     newdata$location_name  == 'Eastern Europe'|
                                     newdata$location_name  == 'North Africa and Middle East'|
                                     newdata$location_name  == 'Australasia'|
                                     newdata$location_name  == 'Western Europe'|
                                     newdata$location_name  == 'Andean Latin America'|
                                     newdata$location_name  == 'Caribbean'|
                                     newdata$location_name  == 'High-income North America'|
                                     newdata$location_name  == 'Western Sub-Saharan Africa'|
                                     newdata$location_name  == 'South Asia'|
                                     newdata$location_name  == 'Oceania'|
                                     newdata$location_name  == 'Central Sub-Saharan Africa'|
                                     newdata$location_name  == 'Central Latin America'|
                                     newdata$location_name  == 'Southern Latin America'|
                                     newdata$location_name  == 'Tropical Latin America'|
                                     newdata$location_name  == 'Eastern Sub-Saharan Africa'|
                                     newdata$location_name  == 'Southern Sub-Saharan Africa'
                                     ))
unique(IBD_region$location_name)###检查
write.csv(IBD_region,"IBD_region.csv")
####204个国家
IBD_country <-subset(newdata,(newdata$location_name  != 'Central Europe, Eastern Europe, and Central Asia'&
                              newdata$location_name  != 'High-income'&
                              newdata$location_name  != 'Latin America and Caribbean'&
                              newdata$location_name  != 'North Africa and Middle East'&
                              newdata$location_name  != 'South Asia'&
                              newdata$location_name  != 'Southeast Asia, East Asia, and Oceania'&
                              newdata$location_name  != 'Sub-Saharan Africa'&
                              newdata$location_name  != 'Global'&
                                       newdata$location_name  != 'High-income Asia Pacific'&
                                       newdata$location_name  != 'Central Asia'&
                                       newdata$location_name  != 'Southeast Asia'&
                                       newdata$location_name  != 'East Asia'&
                                       newdata$location_name  != 'Central Europe'&
                                       newdata$location_name  != 'Eastern Europe'&
                                       newdata$location_name  != 'North Africa and Middle East'&
                                       newdata$location_name  != 'Australasia'&
                                       newdata$location_name  != 'Western Europe'&
                                       newdata$location_name  != 'Andean Latin America'&
                                       newdata$location_name  != 'Caribbean'&
                                       newdata$location_name  != 'High-income North America'&
                                       newdata$location_name  != 'Western Sub-Saharan Africa'&
                                       newdata$location_name  != 'South Asia'&
                                       newdata$location_name  != 'Oceania'&
                                       newdata$location_name  != 'Central Sub-Saharan Africa'&
                                       newdata$location_name  != 'Central Latin America'&
                                       newdata$location_name  != 'Southern Latin America'&
                                       newdata$location_name  != 'Tropical Latin America'&
                                       newdata$location_name  != 'Eastern Sub-Saharan Africa'&
                                       newdata$location_name  != 'Southern Sub-Saharan Africa'&
                                newdata$location_name  != 'High SDI'&
                                newdata$location_name  != 'High-middle SDI'&
                                newdata$location_name  != 'Middle SDI'&
                                newdata$location_name  != 'Low-middle SDI'&
                                newdata$location_name  != 'Low SDI'))
unique(IBD_country$location_name)###检查


write.csv(IBD_country,"IBD_country.csv")




IBD3 <-subset(IBD_country,(IBD_country$year  == '1990'|
                             IBD_country$year  == '2021')&
                             (IBD_country$age_name  == 'Age-standardized'))

write.csv(IBD3,"IBD3.csv")







