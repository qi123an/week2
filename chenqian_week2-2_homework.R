# ============================================
# 第三章：基本数据管理
# 姓名：[chenqian]
# 日期：2026-05-23
# ============================================

# 加载必要的包
library(dplyr)
library(tidyr)

# ============================================
# 准备数据：创建领导行为数据框
# ============================================

leadership <- data.frame(
  manager = c(1, 2, 3, 4, 5),
  date = c("10/24/14", "10/28/14", "10/01/14", "10/12/14", "05/01/14"),
  country = c("US", "US", "UK", "UK", "UK"),
  gender = c("M", "F", "F", "M", "F"),
  age = c(32, 45, 25, 39, 99),    # 99 编码为缺失值
  q1 = c(5, 3, 3, 3, 2),
  q2 = c(4, 5, 5, 3, 2),
  q3 = c(5, 2, 5, 4, 1),
  q4 = c(5, 5, 5, NA, 2),
  q5 = c(5, 5, 2, NA, 1)
)

# 添加身高体重变量（用于后续计算BMI）
leadership$height <- c(175, 165, 170, 180, 168)  # 单位：cm
leadership$weight <- c(75, 62, 70, 85, 65)       # 单位：kg

# 查看原始数据
print("原始数据：")
print(leadership)

# ============================================
# 1.创建新变量
# ============================================

# 1.1 使用 $ 符号创建总分变量（q1到q5之和）
leadership$total_score <- leadership$q1 + leadership$q2 + leadership$q3 + leadership$q4 + leadership$q5
print("使用$创建的总分变量：")
print(leadership$total_score)

# 1.2 使用 transform() 函数创建平均分变量
leadership <- transform(leadership, 
                        mean_score = (q1 + q2 + q3 + q4 + q5) / 5)
print("使用transform创建的平均分变量：")
print(leadership$mean_score)

# 1.3 使用 dplyr 的 mutate() 函数创建标准化分数
leadership <- leadership %>% 
  mutate(std_q1 = (q1 - mean(q1, na.rm = TRUE)) / sd(q1, na.rm = TRUE))
print("使用mutate创建的标准分变量：")
print(leadership$std_q1)

# ============================================
# 2.变量重编码
# ============================================

# 2.1 将 age 中的 99 重编码为 NA
leadership$age[leadership$age == 99] <- NA
print("重编码后的年龄变量：")
print(leadership$age)

# 2.2 使用 within() 函数创建年龄段分组（agecat）
leadership <- within(leadership, {
  agecat <- NA
  agecat[age < 40] <- "Young"
  agecat[age >= 40 & age <= 55] <- "Middle"
  agecat[age > 55] <- "Elder"
})
print("年龄段分组：")
print(leadership$agecat)

# 2.3 将 gender 的 "M"/"F" 重编码为 "Male"/"Female"
leadership$gender <- ifelse(leadership$gender == "M", "Male", "Female")
print("重编码后的性别：")
print(leadership$gender)

# ============================================
# 3.变量重命名
# ============================================

# 3.1 使用 names() 函数修改列名
names(leadership)[1] <- "manager_id"
names(leadership)[2] <- "survey_date"
print("修改后的列名：")
print(names(leadership))

# 3.2 使用 dplyr 的 rename() 函数批量重命名
leadership <- leadership %>%
  rename(
    country_code = country,
    age_years = age,
    item1 = q1,
    item2 = q2,
    item3 = q3,
    item4 = q4,
    item5 = q5
  )
print("批量重命名后的列名：")
print(names(leadership))

# ============================================
# 4.缺失值处理
# ============================================

# 4.1 检测缺失值
print("缺失值检测（整个数据框）：")
print(is.na(leadership))

print("item4列的缺失值：")
print(is.na(leadership$item4))

# 4.2 统计每列的缺失值数量
na_count <- colSums(is.na(leadership))
print("每列的缺失值数量：")
print(na_count)

# 4.3 使用 na.omit() 删除包含缺失值的行
leadership_clean <- na.omit(leadership)
print("删除缺失值后的数据行数：")
print(nrow(leadership_clean))

# 4.4 用均值填补 item4 的缺失值
leadership$item4[is.na(leadership$item4)] <- mean(leadership$item4, na.rm = TRUE)
print("填补缺失值后的item4：")
print(leadership$item4)

# ============================================
# 5.日期值处理
# ============================================

# 5.1 将字符型日期转换为 Date 类型
leadership$survey_date <- as.Date(leadership$survey_date, format = "%m/%d/%y")
print("转换后的日期格式：")
print(leadership$survey_date)
print(class(leadership$survey_date))

# 5.2 提取日期的年、月、日
leadership <- leadership %>%
  mutate(
    year = format(survey_date, "%Y"),
    month = format(survey_date, "%m"),
    day = format(survey_date, "%d")
  )
print("提取的年月日：")
print(leadership[, c("survey_date", "year", "month", "day")])

# 5.3 创建当前日期并计算调查距离今天的天数
today <- Sys.Date()
leadership <- leadership %>%
  mutate(days_ago = as.numeric(today - survey_date))
print("距离今天的天数：")
print(leadership$days_ago)

# ============================================
# 6.数据类型转换
# ============================================

# 6.1 将 numeric 转换为 character
leadership$age_years_char <- as.character(leadership$age_years)
print("数值转字符：")
print(class(leadership$age_years_char))

# 6.2 将 character 转换为 factor
leadership$country_code <- as.factor(leadership$country_code)
print("字符转因子：")
print(class(leadership$country_code))

# 6.3 将 factor 转换为 numeric（注意正确方式）
# 错误的转换方式
wrong_convert <- as.numeric(leadership$country_code)
print("错误转换（得到编码）：")
print(wrong_convert)

# 正确的转换方式（先转字符再转数值）
correct_convert <- as.numeric(as.character(leadership$country_code))
print("正确转换：")
print(correct_convert)

# ============================================
# 7.数据排序
# ============================================

# 7.1 按年龄升序排序
sorted_by_age <- leadership[order(leadership$age_years), ]
print("按年龄升序排序：")
print(sorted_by_age[, c("manager_id", "age_years")])

# 7.2 按性别升序、总分降序排序
sorted_by_gender_score <- leadership[order(leadership$gender, -leadership$total_score), ]
print("按性别升序、总分降序排序：")
print(sorted_by_gender_score[, c("manager_id", "gender", "total_score")])

# 7.3 使用 dplyr 的 arrange() 函数
sorted_dplyr <- leadership %>%
  arrange(gender, desc(total_score))
print("使用dplyr排序：")
print(sorted_dplyr[, c("manager_id", "gender", "total_score")])

# ============================================
# 8.数据合并
# ============================================

# 8.1 创建第二个数据框用于合并
new_info <- data.frame(
  manager_id = c(1, 2, 3),
  department = c("HR", "IT", "Sales"),
  bonus = c(5000, 6000, 4500)
)

# 8.2 使用 merge() 合并数据框
leadership_merged <- merge(leadership, new_info, by = "manager_id", all.x = TRUE)
print("合并后的数据框：")
print(leadership_merged[, c("manager_id", "department", "bonus")])

# 8.3 创建另一个数据框用于按行合并
new_managers <- data.frame(
  manager_id = c(6, 7),
  survey_date = as.Date(c("11/01/14", "11/15/14"), format = "%m/%d/%y"),
  country_code = factor(c("US", "UK")),
  gender = c("Male", "Female"),
  age_years = c(35, 42),
  height = c(172, 168),
  weight = c(72, 60),
  item1 = c(4, 5),
  item2 = c(4, 4),
  item3 = c(3, 5),
  item4 = c(4, 4),
  item5 = c(5, 5),
  total_score = c(20, 23),
  mean_score = c(4, 4.6),
  std_q1 = c(0.5, 1.2),
  agecat = c("Young", "Middle"),
  year = c("2014", "2014"),
  month = c("11", "11"),
  day = c("01", "15"),
  days_ago = c(4000, 4000),
  age_years_char = c("35", "42")
)

# 确保两数据框列名一致后合并
common_cols <- intersect(names(leadership), names(new_managers))
all_managers <- rbind(leadership[, common_cols], new_managers[, common_cols])
print("按行合并后的总行数：")
print(nrow(all_managers))

# ============================================
# 9.数据集取子集
# ============================================

# 9.1 使用方括号选择特定列
selected_cols <- leadership[, c("manager_id", "gender", "total_score")]
print("选择的特定列：")
print(selected_cols)

# 9.2 删除列（使用负索引）
no_id_cols <- leadership[, -which(names(leadership) == "manager_id")]
print("删除manager_id列后的列名：")
print(names(no_id_cols))

# 9.3 选择满足条件的行（年龄大于40且总分大于15的女性）
filtered_rows <- leadership[!is.na(leadership$age_years) & 
                              leadership$age_years > 40 & 
                              leadership$gender == "Female" & 
                              leadership$total_score > 15, ]
print("筛选出的行：")
print(filtered_rows)

# 9.4 使用 subset() 函数
subset_data <- subset(leadership, 
                      age_years > 35 & country_code == "US",
                      select = c(manager_id, age_years, total_score))
print("使用subset筛选：")
print(subset_data)

# 9.5 随机抽样3行
set.seed(123)
sample_rows <- leadership[sample(1:nrow(leadership), 3), ]
print("随机抽样的3行：")
print(sample_rows[, c("manager_id", "age_years")])

# ============================================
# 10.使用 dplyr 进行数据操作
# ============================================

# 10.1 使用管道操作进行链式处理
result <- leadership %>%
  filter(!is.na(age_years)) %>%
  mutate(bmi = weight / (height/100)^2) %>%
  group_by(gender) %>%
  summarise(
    avg_age = mean(age_years, na.rm = TRUE),
    avg_total = mean(total_score, na.rm = TRUE),
    avg_bmi = mean(bmi, na.rm = TRUE),
    count = n()
  )
print("dplyr链式操作结果：")
print(result)

# 10.2 选择特定列并排序
result2 <- leadership %>%
  filter(age_years > 30 & !is.na(age_years)) %>%
  select(manager_id, gender, age_years, total_score, height, weight) %>%
  arrange(desc(total_score))
print("dplyr选择排序结果：")
print(result2)

# 10.3 分组汇总统计
summary_stats <- leadership %>%
  group_by(country_code, gender) %>%
  summarise(
    mean_age = mean(age_years, na.rm = TRUE),
    mean_score = mean(total_score, na.rm = TRUE),
    sd_score = sd(total_score, na.rm = TRUE),
    n = n()
  )
print("分组汇总统计：")
print(summary_stats)

# ============================================
# 11.综合应用（完整数据清洗流程）
# ============================================

# 11.1 完整的数据清洗流程
leadership_final <- leadership %>%
  # 步骤1：处理缺失值
  mutate(
    age_years = ifelse(is.na(age_years), median(age_years, na.rm = TRUE), age_years),
    item5 = ifelse(is.na(item5), median(item5, na.rm = TRUE), item5)
  ) %>%
  # 步骤2：重新计算总分和平均分
  mutate(
    total_score = item1 + item2 + item3 + item4 + item5,
    mean_score = total_score / 5,
    performance_level = case_when(
      total_score >= 20 ~ "High",
      total_score >= 15 ~ "Medium",
      TRUE ~ "Low"
    )
  ) %>%
  # 步骤3：重编码分类变量
  mutate(
    gender = factor(gender, levels = c("Male", "Female")),
    performance_level = factor(performance_level, levels = c("Low", "Medium", "High"))
  ) %>%
  # 步骤4：选择需要的列
  select(manager_id, survey_date, country_code, gender, age_years, 
         height, weight, total_score, mean_score, performance_level) %>%
  # 步骤5：排序
  arrange(country_code, desc(total_score))

print("完整数据清洗流程结果：")
print(leadership_final)

# 11.2 导出清洗后的数据
write.csv(leadership_final, "leadership_cleaned.csv", row.names = FALSE)
print("数据已导出为 leadership_cleaned.csv")

# ============================================
# 12.使用 sqldf 包
# ============================================

# 安装并加载 sqldf（如果还没有安装）
if (!require(sqldf)) {
  install.packages("sqldf")
  library(sqldf)
}

# 使用 SQL 查询
sql_result <- sqldf("
  SELECT 
    country_code,
    gender,
    AVG(age_years) as avg_age,
    AVG(total_score) as avg_score,
    COUNT(*) as count
  FROM leadership
  WHERE age_years IS NOT NULL
  GROUP BY country_code, gender
  ORDER BY avg_score DESC
")

print("SQL查询结果：")
print(sql_result)

# ============================================
# 查看最终数据摘要
# ============================================

print("===== 数据摘要 =====")
print("数据维度：")
print(dim(leadership_final))
print("\n数据结构：")
str(leadership_final)
print("\n数据前6行：")
head(leadership_final)

# ============================================
# 保存命令历史
# ============================================

# 请将"你的名字"替换为实际姓名后取消注释运行
# savehistory(file = paste0("chenqian_week2-2_R_history_", 
#                           format(Sys.time(), "%Y%m%d_%H%M%S"), 
#                           ".Rhistory"))



print("===== 所有练习完成 =====")
