# 第二章练习题代码
# 姓名：[chenqian]
# 日期：2026-05-22
# ============================================

# 运行数据准备代码
patient_id <- c("P001", "P002", "P003", "P004", "P005", "P006")
age <- c(45, 52, 37, 64, 29, 58)
sex <- c(1, 2, 2, 1, 1, 2)
group <- c("control", "treat", "treat", "control", "treat", "control")
height <- c(170, 162, 158, 175, 168, 160)
weight <- c(70, 61, 55, 82, 68, 59)
glucose <- c(5.6, 7.8, NA, 6.1, 4.9, 8.2)


# ============================================
# 1. 创建数值型、字符型、逻辑型向量，并分别用class()和typeof()查看类型
# ============================================

# 数值型向量
num_vec <- c(1, 2, 3, 4, 5)
class(num_vec)   # "numeric"
typeof(num_vec)  # "double"

# 字符型向量
char_vec <- c("a", "b", "c", "d", "e")
class(char_vec)   # "character"
typeof(char_vec)  # "character"

# 逻辑型向量
log_vec <- c(TRUE, FALSE, TRUE, FALSE, TRUE)
class(log_vec)   # "logical"
typeof(log_vec)  # "logical"

# ============================================
# 2. 从age中取出第2、4、6个元素，再取出年龄大于50的元素
# ============================================

age[c(2, 4, 6)]        # 第2、4、6个元素
age[age > 50]          # 年龄大于50的元素

# ============================================
# 3. 创建一个3行2列矩阵，分别按行填充和按列填充，比较结果差异
# ============================================

# 按列填充（默认）
mat_col <- matrix(1:6, nrow = 3, ncol = 2, byrow = FALSE)
mat_col

# 按行填充
mat_row <- matrix(1:6, nrow = 3, ncol = 2, byrow = TRUE)
mat_row

# 比较差异：按列填充时，数据先填满第一列再填第二列；
# 按行填充时，数据先填满第一行再填第二行
# 结果矩阵元素位置不同

# ============================================
# 4. 创建一个2×3×2的三维数组，并取出第2层数据
# ============================================

arr <- array(1:12, dim = c(2, 3, 2))
arr
arr[, , 2]    # 取出第2层数据（第3个维度的第2个切片）

# ============================================
# 5. 用上面的变量创建patients数据框，并查看结构、维度、列名和前3行
# ============================================

patients <- data.frame(
  patient_id = patient_id,
  age = age,
  sex = sex,
  group = group,
  height = height,
  weight = weight,
  glucose = glucose
)

str(patients)      # 查看结构
dim(patients)      # 查看维度（行数和列数）
names(patients)    # 查看列名
head(patients, 3)  # 查看前3行

# ============================================
# 6. 把sex转换为因子，标签设为male和female
# ============================================

patients$sex <- factor(patients$sex, 
                       levels = c(1, 2), 
                       labels = c("male", "female"))
str(patients$sex)

# ============================================
# 7. 把group转换为因子，并统计每组人数
# ============================================

patients$group <- factor(patients$group)
table(patients$group)   # 统计每组人数

# ============================================
# 8. 用table()统计sex和group的交叉表
# ============================================

table(patients$sex, patients$group)

# ============================================
# 9. 创建一个列表patient_summary，包含数据框、平均年龄、平均体重、缺失值数量
# ============================================

patient_summary <- list(
  data = patients,
  mean_age = mean(patients$age, na.rm = TRUE),
  mean_weight = mean(patients$weight, na.rm = TRUE),
  missing_glucose = sum(is.na(patients$glucose))
)
patient_summary

# ============================================
# 10. 把patients转换为tibble，并比较patients["age"]和patients$age的结果
# ============================================

library(tibble)
patients_tibble <- as_tibble(patients)
patients_tibble

# 比较：
patients["age"]   # 返回一个数据框（单列）
patients$age      # 返回一个向量
class(patients["age"])   # "data.frame"
class(patients$age)      # "numeric"

# ============================================
# 11. 将patients写出为CSV，再重新读入为patients_from_csv
# ============================================

write.csv(patients, "patients.csv", row.names = FALSE)
patients_from_csv <- read.csv("patients.csv")
head(patients_from_csv)

# ============================================
# 12. 使用readxl::read_excel()读取Excel示例数据
# ============================================

# 需要先安装readxl包：install.packages("readxl")
library(readxl)
# 读取系统自带的示例Excel文件
excel_data <- read_excel(system.file("extdata", "datasets.xlsx", 
                                     package = "readxl"), 
                         sheet = "mtcars")
head(excel_data)

# ============================================
# 13. 给glucose添加变量标签说明，或用注释解释变量含义
# ============================================

# 方法一：使用注释
# glucose: 血糖浓度（单位：mmol/L），正常空腹血糖值范围3.9-6.1 mmol/L

# 方法二：使用Hmisc包添加标签（可选）
# library(Hmisc)
# label(patients$glucose) <- "血糖浓度（mmol/L）"

# 方法三：将标签存储在属性中
attr(patients$glucose, "label") <- "血糖浓度（mmol/L），单位：mmol/L"
attr(patients$glucose, "label")

# ============================================
# 14. 找出glucose中的缺失值位置，并计算非缺失值均值
# ============================================

which(is.na(patients$glucose))           # 缺失值位置
mean(patients$glucose, na.rm = TRUE)     # 非缺失值均值

# ============================================
# 15. 自己构造一个包含向量、矩阵、数据框、因子的综合列表，并分别用$、[[]]、[]取出元素
# ============================================

# 构造综合列表
my_list <- list(
  my_vector = c(10, 20, 30, 40, 50),
  my_matrix = matrix(1:9, nrow = 3, ncol = 3),
  my_df = data.frame(ID = 1:3, Score = c(85, 90, 78)),
  my_factor = factor(c("low", "medium", "high", "medium", "low"))
)
my_list

# 用 $ 取出元素
my_list$my_vector
my_list$my_df

# 用 [[]] 取出元素（双层方括号）
my_list[[1]]      # 取出第一个元素（向量）
my_list[["my_matrix"]]   # 按名称取出矩阵

# 用 [] 取出元素（返回子列表）
my_list[1]        # 返回包含第一个元素的子列表
my_list["my_factor"]      # 返回包含因子的子列表

# 区别：
# [] 返回的是列表（子集）
# [[]] 和 $ 返回的是原始类型的对象（如向量、数据框等）
class(my_list[1])         # "list"
class(my_list[[1]])       # "numeric"

sink("chenqian_week2-1_homework.R",type="output")
