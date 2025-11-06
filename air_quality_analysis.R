# 设置工作目录 (请根据您的实际路径修改)
setwd("d:/zhuo/R/大作业/开放题")
library(tidyverse) # 用于数据处理和可视化
library(lubridate) # 用于日期处理
library(corrplot)  # 用于相关性矩阵可视化
library(randomForest) # 用于随机森林建模
library(caret)     # 用于模型训练和评估
library(GGally)
library(gridExtra)

# 创建用于存储图片的文件夹
if (!dir.exists("image")) {
  dir.create("image")
}


# ====================================================================
# 1. 数据加载和初步探索
# ====================================================================

file_path_station_day <- "d:\\zhuo\\R\\大作业\\开放题\\station_day.csv"
file_path_stations <- "d:\\zhuo\\R\\大作业\\开放题\\stations.csv"

tryCatch({
  air_quality_data <- read.csv(file_path_station_day, stringsAsFactors = FALSE)
  stations_data <- read.csv(file_path_stations, stringsAsFactors = FALSE)
  cat("数据文件读取成功！\n")
}, error = function(e) {
  cat("文件读取失败：", e$message, "\n")
})

# 合并数据，加入城市信息
air_quality_data <- merge(air_quality_data, stations_data[, c("StationId", "City")], by = "StationId", all.x = TRUE)
cat("\n数据的前6行：\n")
print(head(air_quality_data))
cat("\n数据的基本结构：\n")
print(str(air_quality_data))
cat("\n数据的维度（行数和列数）：\n")
print(dim(air_quality_data))
cat("\n每列的缺失值数量：\n")
missing_values <- colSums(is.na(air_quality_data))
print(missing_values)


cat("\n数据清理前的描述性统计量:\n")
print(summary(air_quality_data))


# ====================================================================
# 2. 数据预处理
# ====================================================================

air_quality_data$Date <- as.Date(air_quality_data$Date)
# 由于StationId, AQI_Bucket列没啥用，直接删除
air_quality_data <- air_quality_data %>% 
  select(-AQI_Bucket)

# 直接删除所有包含缺失值的行
cat("\n删除缺失值之前的行数: ", nrow(air_quality_data), "\n")
air_quality_data_cleaned <- na.omit(air_quality_data)
cat("删除缺失值之后的行数: ", nrow(air_quality_data_cleaned), "\n")

# 检查处理后是否还有缺失值
cat("\n处理后每列的缺失值数量：\n")
print(colSums(is.na(air_quality_data_cleaned)))

cat("\n预处理后的数据框结构：\n")
print(str(air_quality_data_cleaned))


# ====================================================================
# 3. 探索性数据分析 (EDA) 和可视化
# ====================================================================

# 计算描述性统计量
cat("\n清理后数据的描述性统计量：\n")
descriptive_stats <- summary(air_quality_data_cleaned)
print(descriptive_stats)

# --- 可视化分析 ---

# 5. 所有城市的 AQI 时间序列图
cat("\n正在生成所有城市的AQI时间序列图...\n")
png("image/aqi_time_series_all_cities.png", width = 2500, height = 2400)
ggplot(air_quality_data_cleaned, aes(x = Date, y = AQI)) +
  geom_line(aes(color = City), show.legend = FALSE) +
  facet_wrap(~ City, ncol = 3, scales = "free_y") +
  labs(title = "所有城市的AQI时间序列图", x = "日期", y = "AQI值" ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 50, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 25),
    axis.text = element_text(size = 25),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 25),
    strip.text = element_text(size = 25),
    panel.spacing.y = unit(1.5, "lines")
  )
dev.off()
cat("所有城市的AQI时间序列图已保存为 image/aqi_time_series_all_cities.png\n")

# 6. 所有城市 AQI 对比箱线图
cat("\n正在生成所有城市AQI对比箱线图...\n")
png("image/aqi_by_all_cities_boxplot.png", width = 2400, height = 1200)
ggplot(air_quality_data_cleaned, aes(x = reorder(City, AQI, FUN = median), y = AQI, fill = City)) +
  geom_boxplot() +
  labs(title = "所有城市 AQI 分布对比", x = "城市", y = "AQI值") +
  theme_minimal() +
  theme(legend.position = "none", 
        axis.text.x = element_text(angle = 45, hjust = 1, size = 18), 
        axis.text.y = element_text(size = 18),
        axis.title = element_text(size = 25), 
        plot.title = element_text(size = 30))
dev.off()
cat("所有城市AQI对比箱线图已保存为 image/aqi_by_all_cities_boxplot.png\n")

# 7. 各污染物分布密度图
cat("\n正在生成各污染物分布密度图...\n")
png("image/pollutant_density_plots.png", width = 1600, height = 1200)
pollutants <- c("PM2.5", "PM10", "NO", "NO2", "NOx", "NH3", "CO", "SO2", "O3", "Benzene", "Toluene", "Xylene")
air_quality_data_cleaned %>% 
  select(all_of(pollutants)) %>% 
  pivot_longer(cols = everything(), names_to = "Pollutant", values_to = "Concentration") %>% 
  ggplot(aes(x = Concentration, fill = Pollutant)) + 
  geom_density(alpha = 0.7) + 
  facet_wrap(~ Pollutant, scales = "free") + 
  labs(title = "各污染物浓度分布", x = "浓度", y = "密度") + 
  theme_minimal() + 
  theme(legend.position = "none")
dev.off()
cat("各污染物分布密度图已保存为 image/pollutant_density_plots.png\n")

# 8. 关键污染物与AQI关系图
cat("\n正在生成关键污染物与AQI的关系图...\n")
png("image/pollutant_aqi_pairs_plot.png", width = 2000, height = 2000)
key_features <- c("AQI", "PM2.5", "PM10", "NO2", "CO", "SO2", "O3")
GGally::ggpairs(air_quality_data_cleaned[, key_features], title = "关键污染物与AQI关系图") +
  theme(
    plot.title = element_text(size = 50, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 15),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 12)
  )
dev.off()
cat("关键污染物与AQI关系图已保存为 image/pollutant_aqi_pairs_plot.png\n")

# 9. AQI 月度和星期分布
cat("\n正在生成AQI月度和星期分布图...\n")

# 添加月和星期
air_quality_data_cleaned$Month <- factor(month(air_quality_data_cleaned$Date, label = TRUE), ordered = FALSE)
air_quality_data_cleaned$DayOfWeek <- factor(wday(air_quality_data_cleaned$Date, label = TRUE), ordered = FALSE)

# 月度分布图
png("image/aqi_monthly_distribution.png", width = 1000, height = 800)
plot_monthly <- ggplot(air_quality_data_cleaned, aes(x = Month, y = AQI, fill = Month)) + 
  geom_boxplot() + 
  labs(title = "AQI 月度分布", x = "月份", y = "AQI") + 
  theme_minimal() + 
  theme(legend.position = "none", plot.title = element_text(size = 25, face = "bold", hjust = 0.5))
print(plot_monthly)
dev.off()
cat("AQI月度分布图已保存为 image/aqi_monthly_distribution.png\n")

# 星期分布图
png("image/aqi_weekly_distribution.png", width = 1000, height = 800)
plot_weekly <- ggplot(air_quality_data_cleaned, aes(x = DayOfWeek, y = AQI, fill = DayOfWeek)) + 
  geom_boxplot() + 
  labs(title = "AQI 星期分布", x = "星期", y = "AQI") + 
  theme_minimal() + 
  theme(legend.position = "none", plot.title = element_text(size = 25, face = "bold", hjust = 0.5))
print(plot_weekly)
dev.off()
cat("AQI星期分布图已保存为 image/aqi_weekly_distribution.png\n")

# 10. 城市AQI排名分析
cat("\n正在进行城市AQI排名分析...\n")
city_aqi_summary <- air_quality_data_cleaned %>% 
  group_by(City) %>% 
  summarise(Average_AQI = mean(AQI, na.rm = TRUE)) %>% 
  arrange(desc(Average_AQI))

cat("\n空气质量最差的5个城市 (平均AQI最高):\n")
print(head(city_aqi_summary, 5))

cat("\n空气质量最好的5个城市 (平均AQI最低):\n")
print(tail(city_aqi_summary, 5))





# 设置图形输出，保存到文件，避免在终端直接显示
# 我们将为每个图表创建一个文件

# 1. AQI 分布直方图
cat("\n正在生成AQI分布直方图...\n")
png("image/aqi_distribution_histogram.png", width = 800, height = 600)
ggplot(air_quality_data_cleaned, aes(x = AQI)) +
  geom_histogram(binwidth = 10, fill = "skyblue", color = "black") +
  labs(title = "AQI 分布直方图", x = "AQI值", y = "频数") +
  theme_minimal()
dev.off() # 关闭图形设备，保存文件
cat("AQI分布直方图已保存为 image/aqi_distribution_histogram.png\n")

# 2. 所有关键特征的分布直方图
cat("\n正在生成所有关键特征的分布直方图...\n")
png("image/all_features_distribution_histogram.png", width = 2000, height = 1500, res = 150)
all_features_hist_plot <- air_quality_data_cleaned %>% 
  select(all_of(key_features)) %>% 
  pivot_longer(cols = everything(), names_to = "feature", values_to = "value") %>% 
  ggplot(aes(x = value, fill = feature)) + 
  geom_histogram(show.legend = FALSE) + 
  facet_wrap(~ feature, scales = "free") + 
  labs(title = "所有特征的分布直方图", x = "值", y = "频率") + 
  theme_minimal() + 
  theme(
    plot.title = element_text(size = 20, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 10),
    strip.text = element_text(size = 12, face = "bold")
  )
print(all_features_hist_plot)
dev.off()
cat("所有关键特征的分布直方图已保存为 image/all_features_distribution_histogram.png\n")

# 3. AQI 与所有关键特征的散点图 (美化版)
cat("\n正在生成AQI与其他关键特征的美化散点图...\n")
png("image/aqi_vs_all_features_scatterplot_colored.png", width = 2000, height = 1500, res = 150)
aqi_vs_all_plot_colored <- air_quality_data_cleaned %>% 
  select(all_of(key_features)) %>% 
  pivot_longer(cols = -AQI, names_to = "feature", values_to = "value") %>% 
  ggplot(aes(x = value, y = AQI, color = feature)) + 
  geom_point(alpha = 0.4) + 
  geom_smooth(method = "lm", se = FALSE, aes(color = feature), show.legend = FALSE) + 
  facet_wrap(~ feature, scales = "free_x") + 
  labs(title = "AQI 与其他特征散点图", x = "Feature Value", y = "AQI") + 
  theme_minimal() + 
  theme(
    plot.title = element_text(size = 20, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 10),
    strip.text = element_text(size = 12, face = "bold"),
    legend.position = "none"
  )
print(aqi_vs_all_plot_colored)
dev.off()
cat("AQI与其他关键特征的美化散点图已保存为 image/aqi_vs_all_features_scatterplot_colored.png\n")

# 4. 特征相关性热力图
cat("\n正在计算并生成特征相关性热力图...\n")
# 仅选择数值型列进行相关性分析
numeric_data <- air_quality_data_cleaned %>% select_if(is.numeric)
correlation_matrix <- cor(numeric_data)

png("image/correlation_heatmap.png", width = 1000, height = 800)
corrplot(correlation_matrix, method = "color", type = "upper", 
         order = "hclust", tl.col = "black", tl.srt = 45, 
         addCoef.col = "black", number.cex = 0.7)
dev.off()
cat("特征相关性热力图已保存为 image/correlation_heatmap.png\n")



# ====================================================================
# 4. 特征工程和数据标准化
# ====================================================================

# 设定LC_TIME为英文，以确保weekdays()函数返回英文星期
Sys.setlocale("LC_TIME", "English")

# 从Date列中提取时间特征
cat("\n正在进行特征工程，从日期中提取年、月、星期...\n")
air_quality_featured <- air_quality_data_cleaned %>%
  mutate(
    Year = as.numeric(format(Date, "%Y")),
    Month = as.numeric(format(Date, "%m")),
    DayOfWeek = as.numeric(factor(weekdays(Date), levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")))
  ) %>%
  select(-Date) # 移除原始的Date列

cat("特征工程完成，已添加 Year, Month, DayOfWeek 列。\n")

# 数据标准化
# 对所有数值型特征进行Z-score标准化 (均值为0，标准差为1)
cat("\n正在对数值型特征进行Z-score标准化...\n")

# 识别除了目标变量AQI之外的数值型列
features_to_scale <- setdiff(names(air_quality_featured), "AQI")

# 使用 preProcess 函数进行标准化
preproc_values <- preProcess(air_quality_featured[, features_to_scale], method = c("center", "scale"))

# 应用标准化
air_quality_scaled <- predict(preproc_values, air_quality_featured)

cat("数据标准化完成。\n")

# 查看标准化后的数据结构
cat("\n标准化后的数据框结构：\n")
str(air_quality_scaled)



# ====================================================================
# 5. 数据建模
# ====================================================================

# 设置随机种子以保证结果的可复现性
set.seed(123)

# 将数据分割为训练集 (80%) 和测试集 (20%)
cat("\n正在将数据分割为训练集和测试集...\n")
train_index <- createDataPartition(air_quality_scaled$AQI, p = 0.8, list = FALSE)
train_data <- air_quality_scaled[train_index, ]
test_data <- air_quality_scaled[-train_index, ]
cat("数据分割完成。\n")
cat("训练集大小: ", nrow(train_data), "\n")
cat("测试集大小: ", nrow(test_data), "\n")

# --- 模型训练 ---

# 1. 线性回归模型
cat("\n正在训练线性回归模型...\n")
linear_model <- lm(AQI ~ ., data = train_data)
cat("线性回归模型训练完成。\n")

# 查看线性回归模型的摘要
cat("\n线性回归模型摘要：\n")
print(summary(linear_model))

# 2. 随机森林模型
# 由于随机森林计算量较大，这里我们使用较小的 ntree 值以加快速度
# 在实际项目中，可以尝试更大的 ntree 值
cat("\n正在训练随机森林模型... (这可能需要一些时间)\n")
random_forest_model <- randomForest(AQI ~ ., data = train_data, ntree = 100, importance = TRUE)
cat("随机森林模型训练完成。\n")

# 查看随机森林模型的重要性
cat("\n随机森林模型 - 特征重要性：\n")
print(importance(random_forest_model))



# ====================================================================
# 6. 模型评估
# ====================================================================

# --- 在测试集上进行预测 ---
cat("\n正在测试集上进行预测...\n")

# 1. 线性回归模型预测
predictions_lm <- predict(linear_model, newdata = test_data)

# 2. 随机森林模型预测
predictions_rf <- predict(random_forest_model, newdata = test_data)

cat("预测完成。\n")

# --- 计算评估指标 ---
cat("\n正在计算模型评估指标...\n")

# 创建一个函数来计算所有指标
calculate_metrics <- function(actual, predicted) {
  r_squared <- R2(pred = predicted, obs = actual)
  rmse <- RMSE(pred = predicted, obs = actual)
  mae <- MAE(pred = predicted, obs = actual)
  return(list(R_squared = r_squared, RMSE = rmse, MAE = mae))
}

# 计算线性回归模型的指标
metrics_lm <- calculate_metrics(test_data$AQI, predictions_lm)

# 计算随机森林模型的指标
metrics_rf <- calculate_metrics(test_data$AQI, predictions_rf)

# 创建一个数据框，包含真实值和预测值
results_df <- data.frame(
  Actual = test_data$AQI,
  Predicted_LM = predictions_lm,
  Predicted_RF = predictions_rf
)

# 打印评估结果
cat("\n--- 模型评估结果 ---\n")
cat("\n线性回归模型:\n")
print(metrics_lm)

# 绘制线性回归模型的残差图
cat("\n正在生成线性回归模型的残差图...\n")
results_df$Residuals_LM <- test_data$AQI - results_df$Predicted_LM
png("image/linear_model_residuals_plot.png", width = 800, height = 600)
ggplot(results_df, aes(x = Predicted_LM, y = Residuals_LM)) +
  geom_point(alpha = 0.5, color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "线性回归模型：残差 vs. 预测值", x = "预测的 AQI 值", y = "残差") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold", hjust = 0.5))
dev.off()
cat("线性回归模型残差图已保存为 image/linear_model_residuals_plot.png\n")


cat("\n随机森林模型:\n")
print(metrics_rf)



# ====================================================================
# 7. 结果可视化
# ====================================================================

# 绘制随机森林模型的预测值与实际值的对比图
cat("\n正在生成随机森林模型的预测结果可视化图...\n")
png("image/actual_vs_predicted_rf.png", width = 800, height = 600)
ggplot(results_df, aes(x = Actual, y = Predicted_RF)) +
  geom_point(alpha = 0.5, color = "darkgreen") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red", size = 1) +
  labs(
    title = "随机森林模型：真实值 vs. 预测值",
    x = "真实的 AQI 值",
    y = "预测的 AQI 值"
  ) +
  theme_minimal() +
  coord_fixed(ratio = 1) + # 确保x轴和y轴的比例相同
  theme(plot.title = element_text(size = 20, face = "bold", hjust = 0.5))
dev.off()
cat("随机森林模型预测结果图已保存为 image/actual_vs_predicted_rf.png\n")

cat("\n结果可视化完成！\n")

# 绘制随机森林模型的特征重要性图
cat("\n正在生成随机森林模型的特征重要性图...\n")
importance_df <- as.data.frame(importance(random_forest_model))
importance_df$Feature <- rownames(importance_df)

png("image/rf_feature_importance.png", width = 1000, height = 700)
ggplot(importance_df, aes(x = reorder(Feature, `%IncMSE`), y = `%IncMSE`)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() + # 翻转坐标轴，使条形图水平显示
  labs(title = "随机森林模型：特征重要性", x = "特征", y = "MSE增加百分比 (%IncMSE)") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold", hjust = 0.5))
dev.off()
cat("随机森林特征重要性图已保存为 image/rf_feature_importance.png\n")