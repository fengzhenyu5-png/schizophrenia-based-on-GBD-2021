

# 安装并加载必要的包
install.packages("forecast")
#install.packages("readxl")
library(forecast)
library(ggplot2)
library(readxl)
library(ggpubr)
library(lmtest)


both_in <- read_excel("data.xlsx", sheet = 1)

# 将数据转换为时间序列对象
both_in_ts <- ts(both_in$val, start = 1990, frequency = 1)

# 检查数据
plot(both_in_ts)

# 拟合ARIMA模型
fit1 <- auto.arima(both_in_ts)
fit1
summary(fit1)

# 参数显著性检验
cat("\n---- 参数显著性检验 ----\n")
print(coeftest(fit1))

# 模型评价指标
cat("\n---- 模型评价指标 ----\n")
acc <- accuracy(fit1)
fitted_values <- fitted(fit1)
actual <- both_in_ts

# 计算扩展指标
metrics <- data.frame(
  MSE = acc[,"RMSE"]^2,
  RMSE = acc[,"RMSE"],
  MAE = acc[,"MAE"],
  MAPE = acc[,"MAPE"],
  MASE = acc[,"MASE"],
  sMAPE = mean(200*abs(actual - fitted_values)/(abs(actual) + abs(fitted_values))),
  R2 = 1 - (sum((actual - fitted_values)^2)/sum((actual - mean(actual))^2)))

write.csv(metrics, "metrics.csv")

  
  # 进行预测
  forecasted_values1 <- forecast(fit1, h = 15, level = 95)
  # 将预测结果转换为数据框
  Actual <- data.frame(             
    Year = c(time(both_in_ts)),
    Value = c(as.numeric(both_in_ts)),
    Type = c(rep("Actual", length(both_in_ts))))
 
   Forecast <- data.frame(             
    Year = c(time(forecasted_values1$mean)),
    Value = c(as.numeric(forecasted_values1$mean)),
    min = c(as.numeric(forecasted_values1$lower)),
    max = c(as.numeric(forecasted_values1$upper)),
    Type = c( rep("Forecast", length(forecasted_values1$mean))))
  
  # 确保所有Year列为Date类型
  Actual$Year <- as.Date(paste0(Actual$Year, "-01-01"))
  Forecast$Year <- as.Date(paste0(Forecast$Year, "-01-01"))
  
  
  # 绘制预测结果
  
  p1 <- ggplot() +
    # 历史数据（灰色实线）
    geom_line(data = Actual, aes(x = Year, y = Value, color = "Actual"), linewidth = 0.8) +
    # 预测值（蓝色虚线）
    geom_line(data = Forecast, aes(x = Year, y = Value, color = "Forecast"), linewidth = 0.8, linetype = "dashed") +
    # 置信区间（浅蓝色区域） 
    geom_ribbon( data = Forecast,aes(x = Year, ymin = min, ymax = max),fill = "#56B4E9", alpha = 0.2 ) +
    # 坐标轴与主题设置
    scale_x_date(date_breaks = "1 years", date_labels = "%Y", expand = c(0.02, 0)) +
    scale_y_continuous(limits = c(15, 16)) +
    # 颜色和图例设置
    scale_color_manual(name = "Legend", values = c("Actual" = "grey50", "Forecast" = "#0072B2")) +
    # 标题和标签
    labs(
      title = "Prediction of ASIR to 2036",
      x = "Year",
      y = "ASIR (per 100000)",
      caption = "Method: ARIMA"
    ) +
    # 主题设置
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.major = element_line(color = "grey90"),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 16),
      plot.subtitle = element_text(hjust = 0.5, color = "grey40"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom"  # 将图例放在底部
    )
  p1
  
  