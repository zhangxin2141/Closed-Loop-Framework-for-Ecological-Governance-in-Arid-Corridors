# 加载必要的包
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("reshape2")) install.packages("reshape2")
if (!require("scales")) install.packages("scales") # 新增：用于rescale函数
library(ggplot2)
library(reshape2)
library(scales) # 加载scales包

#### 数据处理部分 ####
my_data <- read.csv("E:\\silu_shengtai\\spearman.csv", header = TRUE, stringsAsFactors = FALSE)

# 提取第一列作为行名称（y轴）
row_names <- my_data[, 1]

# 提取数值部分（从第二列开始）并设置列名（x轴）
data_values <- my_data[, -1, drop = FALSE]

# 将数据转换为矩阵并设置行名
data_matrix <- as.matrix(data_values)
rownames(data_matrix) <- row_names

# 将矩阵转换为长格式（Var1对应y轴，Var2对应x轴）
corr_long <- melt(data_matrix, value.name = "value")

# 为数值添加三个星号角标
corr_long$label <- paste0(round(corr_long$value, 2), "***")

#### 绘图部分 ####
# 1. 定义色带三色端点（负相关、中性、正相关）
color_endpoints <- c("#29746f", "#fafafa", "#e36f55")  

# 2. 生成连续渐变色带（100个平滑渐变颜色）
custom_cmap <- colorRampPalette(color_endpoints)(100)  

ggplot(data = corr_long, aes(x = Var2, y = Var1)) +
  # 绘制热图主体（修正size/linewidth冲突问题）
  geom_tile(aes(fill = value), color = "white", linewidth = 0.5) +
  # 添加带星号的数值标签
  geom_text(aes(label = label), size = 3.5) +
  # 为绝对值大于0.5的单元格添加粗框
  geom_rect(data = subset(corr_long, abs(value) > 0.5),
            aes(xmin = as.numeric(Var2) - 0.5,
                xmax = as.numeric(Var2) + 0.5,
                ymin = as.numeric(Var1) - 0.5,
                ymax = as.numeric(Var1) + 0.5),
            fill = NA, color = "#990033", linewidth = 1.5, inherit.aes = FALSE) +
  # 修正颜色梯度配置（核心修改部分）
  scale_fill_gradientn(
    colors = custom_cmap,  # ① 替换为自定义的连续渐变色带
    values = rescale(c(-1, 0, 1)), # ② 匹配三色端点的[-1,0,1]映射（负→中→正）
    limits = c(-1, 1),     # ③ 修正limit→limits拼写错误
    name = "相关系数"
  ) +
  # 设置标题和轴标签
  labs(title = "变量间相关系数热图", x = NULL, y = NULL) +
  # 设置主题
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold", size = 14),
    axis.text.y = element_text(face = "bold", size = 14),
    aspect.ratio = 0.3
  )