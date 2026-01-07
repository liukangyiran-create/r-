# ============================================================
# BIOS203 Quantitative Skills - R Code Template
# 定量技能考试 R 代码模板
# ============================================================

# ============================================================
# PART 1: 数据导入与基础操作 (Data Import & Basic Operations)
# ============================================================

# 1.1 导入CSV文件
data <- read.csv("filename.csv")
data <- read.csv("filename.csv", header = TRUE)  # 有表头

# 1.2 查看数据结构
head(data)           # 前6行
str(data)            # 数据结构
summary(data)        # 描述性统计摘要
names(data)          # 列名

# 1.3 访问数据列
data$column_name     # 用$符号
data[, "column_name"] # 用列名
data[, 1]            # 用列索引

# ============================================================
# PART 2: 描述性统计 (Descriptive Statistics)
# ============================================================

# 2.1 基本统计量
mean(data$variable)              # 均值
median(data$variable)            # 中位数
sd(data$variable)                # 标准差
var(data$variable)               # 方差
min(data$variable)               # 最小值
max(data$variable)               # 最大值
range(data$variable)             # 范围
length(data$variable)            # 样本量

# 2.2 处理缺失值
mean(data$variable, na.rm = TRUE)  # 忽略NA值

# 2.3 分组描述性统计
tapply(data$value, data$group, mean)   # 按组计算均值
tapply(data$value, data$group, sd)     # 按组计算标准差

# 或使用 aggregate
aggregate(value ~ group, data = data, FUN = mean)
aggregate(value ~ group, data = data, FUN = sd)

# ============================================================
# PART 3: 正态性检验 (Normality Tests)
# ============================================================

# 3.1 Shapiro-Wilk 检验 (n < 50 推荐)
shapiro.test(data$variable)
# p > 0.05 → 数据符合正态分布
# p < 0.05 → 数据不符合正态分布

# 3.2 Q-Q图 (视觉检验)
qqnorm(data$variable, main = "Q-Q Plot")
qqline(data$variable, col = "red")

# 3.3 直方图
hist(data$variable, 
     main = "Histogram of Variable",
     xlab = "Variable",
     col = "lightblue",
     breaks = 10)

# ============================================================
# PART 4: 配对t检验 (Paired t-test)
# 适用场景: 同一组受试者的前后测量比较
# 例如: 药物治疗前后、训练前后
# ============================================================

# 4.1 数据格式1: 两个独立向量
before <- c(120, 118, 125, 130, 122, 128, 119, 121, 126, 124)
after <- c(115, 112, 120, 125, 118, 122, 114, 116, 121, 119)

# 配对t检验
result_paired <- t.test(before, after, paired = TRUE)
result_paired

# 4.2 数据格式2: 从数据框中提取
result_paired <- t.test(data$before, data$after, paired = TRUE)

# 4.3 单侧检验 (如果有方向性假设)
t.test(before, after, paired = TRUE, alternative = "greater")  # before > after
t.test(before, after, paired = TRUE, alternative = "less")     # before < after

# 4.4 检验假设：差值的正态性
differences <- before - after
shapiro.test(differences)

# 4.5 提取检验结果
result_paired$statistic   # t值
result_paired$parameter   # 自由度
result_paired$p.value     # p值
result_paired$conf.int    # 置信区间
result_paired$estimate    # 均值差

# 4.6 配对数据箱线图
boxplot(before, after,
        names = c("Before", "After"),
        xlab = "Time Point",
        ylab = "Heart Rate (beats/min)",
        main = "Heart Rate Before and After Treatment",
        col = c("lightblue", "lightgreen"))

# 4.7 配对数据的前后连线图 (更直观展示配对关系)
# 创建数据框
paired_data <- data.frame(
  Subject = rep(1:length(before), 2),
  Time = rep(c("Before", "After"), each = length(before)),
  Value = c(before, after)
)

# 使用基础R绑制
plot(c(1, 2), c(mean(before), mean(after)), 
     type = "n", xlim = c(0.5, 2.5), 
     ylim = range(c(before, after)),
     xlab = "Time Point", ylab = "Value",
     xaxt = "n", main = "Paired Observations")
axis(1, at = c(1, 2), labels = c("Before", "After"))
for(i in 1:length(before)) {
  lines(c(1, 2), c(before[i], after[i]), col = "gray")
  points(c(1, 2), c(before[i], after[i]), pch = 19)
}

# ============================================================
# PART 5: 独立样本t检验 (Independent Two-Sample t-test)
# 适用场景: 比较两个独立组的均值
# ============================================================

# 5.1 基本用法
group1 <- c(23, 25, 28, 30, 27, 26, 24, 29)
group2 <- c(30, 32, 35, 33, 31, 34, 36, 32)

result_ind <- t.test(group1, group2)
result_ind

# 5.2 使用公式语法 (推荐)
# 数据格式: 一列是数值，一列是分组变量
result_ind <- t.test(value ~ group, data = data)

# 5.3 方差齐性检验 (Levene's test 或 F-test)
var.test(group1, group2)  # F检验
# p > 0.05 → 方差齐性，使用 var.equal = TRUE
# p < 0.05 → 方差不齐，使用 var.equal = FALSE (默认Welch校正)

# 5.4 方差齐性假设下的t检验
t.test(group1, group2, var.equal = TRUE)

# 5.5 箱线图比较两组
boxplot(value ~ group, data = data,
        xlab = "Group",
        ylab = "Measurement",
        main = "Comparison Between Groups",
        col = c("lightblue", "lightgreen"))

# ============================================================
# PART 6: 单因素方差分析 (One-way ANOVA)
# 适用场景: 比较3组或以上独立样本的均值
# 例如: 不同饮食方式对心率的影响
# ============================================================

# 6.1 创建示例数据
mediterranean <- c(68, 72, 70, 69, 71, 73, 67, 70)
high_protein <- c(75, 78, 76, 74, 77, 79, 75, 76)
plant_based <- c(65, 68, 66, 67, 69, 64, 66, 68)
control <- c(72, 74, 73, 71, 75, 72, 74, 73)

# 整理成数据框格式
diet_data <- data.frame(
  heart_rate = c(mediterranean, high_protein, plant_based, control),
  diet = factor(rep(c("Mediterranean", "High-protein", "Plant-based", "Control"), 
                    each = 8))
)

# 6.2 执行ANOVA
anova_result <- aov(heart_rate ~ diet, data = diet_data)
summary(anova_result)

# 6.3 检验假设
# 正态性检验 (对残差)
shapiro.test(residuals(anova_result))

# 方差齐性检验 (Bartlett's test)
bartlett.test(heart_rate ~ diet, data = diet_data)

# 6.4 事后比较 (Post-hoc tests) - 如果ANOVA显著
TukeyHSD(anova_result)

# 6.5 箱线图
boxplot(heart_rate ~ diet, data = diet_data,
        xlab = "Diet Type",
        ylab = "Resting Heart Rate (beats/min)",
        main = "Effect of Diet on Heart Rate",
        col = c("lightblue", "lightgreen", "lightyellow", "lightpink"))

# 6.6 带误差条的条形图
# 计算均值和标准误
means <- tapply(diet_data$heart_rate, diet_data$diet, mean)
sds <- tapply(diet_data$heart_rate, diet_data$diet, sd)
ns <- tapply(diet_data$heart_rate, diet_data$diet, length)
se <- sds / sqrt(ns)  # 标准误

# 绑制条形图
bar_plot <- barplot(means, 
                    ylim = c(0, max(means + se) * 1.2),
                    xlab = "Diet Type",
                    ylab = "Mean Heart Rate (beats/min)",
                    main = "Effect of Diet on Heart Rate",
                    col = c("lightblue", "lightgreen", "lightyellow", "lightpink"))

# 添加误差条
arrows(bar_plot, means - se, bar_plot, means + se, 
       angle = 90, code = 3, length = 0.1)

# ============================================================
# PART 7: 相关分析 (Correlation Analysis)
# 适用场景: 分析两个连续变量之间的关系
# 例如: 1970年和1980年鱼价格的关系
# ============================================================

# 7.1 创建示例数据
price_1970 <- c(12, 15, 18, 22, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70)
price_1980 <- c(25, 32, 38, 45, 52, 62, 72, 85, 95, 105, 115, 125, 138, 150)

# 7.2 Pearson相关系数 (参数检验，假设正态分布)
cor_result <- cor.test(price_1970, price_1980, method = "pearson")
cor_result

# 7.3 Spearman相关系数 (非参数检验，不要求正态分布)
cor_result_spearman <- cor.test(price_1970, price_1980, method = "spearman")
cor_result_spearman

# 7.4 提取结果
cor_result$estimate   # 相关系数 r
cor_result$p.value    # p值
cor_result$conf.int   # 95% 置信区间

# 7.5 解释相关系数
# |r| < 0.3  → 弱相关
# 0.3 ≤ |r| < 0.7 → 中等相关
# |r| ≥ 0.7 → 强相关

# 7.6 散点图
plot(price_1970, price_1980,
     xlab = "Price in 1970 (cents/pound)",
     ylab = "Price in 1980 (cents/pound)",
     main = "Relationship Between Fish Prices in 1970 and 1980",
     pch = 19,        # 实心圆点
     col = "blue")

# 添加回归线
abline(lm(price_1980 ~ price_1970), col = "red", lwd = 2)

# 添加相关系数到图上
r_value <- round(cor_result$estimate, 3)
p_value <- format(cor_result$p.value, digits = 3)
legend("topleft", 
       legend = paste("r =", r_value, ", p =", p_value),
       bty = "n")

# 7.7 检验Pearson相关的假设
# 正态性
shapiro.test(price_1970)
shapiro.test(price_1980)

# ============================================================
# PART 8: 非参数检验 (Non-parametric Tests)
# 当数据不满足正态性假设时使用
# ============================================================

# 8.1 Wilcoxon符号秩检验 (替代配对t检验)
wilcox.test(before, after, paired = TRUE)

# 8.2 Mann-Whitney U检验 (替代独立样本t检验)
wilcox.test(group1, group2)
# 或
wilcox.test(value ~ group, data = data)

# 8.3 Kruskal-Wallis检验 (替代单因素ANOVA)
kruskal.test(heart_rate ~ diet, data = diet_data)

# ============================================================
# PART 9: 图表规范与Figure Legend模板
# ============================================================

# 9.1 设置图形参数
par(mar = c(5, 5, 4, 2))  # 边距: 下、左、上、右
par(cex.lab = 1.2)        # 坐标轴标签大小
par(cex.axis = 1.0)       # 坐标轴刻度大小
par(cex.main = 1.3)       # 标题大小

# 9.2 保存图形
# PNG格式
png("figure1.png", width = 800, height = 600, res = 100)
# ... 绑图代码 ...
dev.off()

# PDF格式
pdf("figure1.pdf", width = 8, height = 6)
# ... 绑图代码 ...
dev.off()

# ============================================================
# PART 10: 结果报告模板 (Results Reporting Templates)
# ============================================================

# 10.1 配对t检验报告模板
# "A paired t-test revealed a significant difference in heart rate 
#  before (M = XX.X, SD = X.XX) and after (M = XX.X, SD = X.XX) 
#  treatment with Drug X, t(df) = X.XX, p = X.XXX."

# 10.2 独立样本t检验报告模板
# "An independent samples t-test showed a significant difference 
#  between Group A (M = XX.X, SD = X.XX) and Group B (M = XX.X, SD = X.XX), 
#  t(df) = X.XX, p = X.XXX."

# 10.3 ANOVA报告模板
# "A one-way ANOVA revealed a significant effect of diet on heart rate, 
#  F(df1, df2) = X.XX, p = X.XXX. Post-hoc Tukey tests showed that..."

# 10.4 相关分析报告模板
# "A Pearson correlation analysis revealed a strong positive correlation 
#  between fish prices in 1970 and 1980, r = X.XX, p < 0.001."

# ============================================================
# PART 11: Figure Legend 模板
# ============================================================

# 配对数据箱线图:
# "Figure X. Boxplot showing [variable] before and after [treatment] 
#  in [n] participants. The box represents the interquartile range (IQR), 
#  the horizontal line indicates the median, and whiskers extend to 
#  1.5 × IQR."

# 多组比较箱线图:
# "Figure X. Boxplot comparing [variable] across [n] groups. 
#  Groups are [list groups]. The box represents the interquartile range, 
#  with the median shown as a horizontal line."

# 散点图:
# "Figure X. Scatter plot showing the relationship between [variable 1] 
#  and [variable 2] for [n] observations. The red line represents the 
#  linear regression fit (r = X.XX, p = X.XXX)."

# ============================================================
# PART 12: 完整案例 - Drug X心率研究
# ============================================================

# 模拟数据
set.seed(123)
n <- 30
heart_before <- round(rnorm(n, mean = 75, sd = 8))
heart_after <- round(heart_before - rnorm(n, mean = 5, sd = 3))

drug_data <- data.frame(
  participant = 1:n,
  before = heart_before,
  after = heart_after
)

# 描述性统计
cat("Before treatment: Mean =", round(mean(drug_data$before), 1), 
    ", SD =", round(sd(drug_data$before), 2), "\n")
cat("After treatment: Mean =", round(mean(drug_data$after), 1), 
    ", SD =", round(sd(drug_data$after), 2), "\n")

# 正态性检验 (对差值)
drug_data$diff <- drug_data$before - drug_data$after
shapiro.test(drug_data$diff)

# 配对t检验
result <- t.test(drug_data$before, drug_data$after, paired = TRUE)
print(result)

# 箱线图
boxplot(drug_data$before, drug_data$after,
        names = c("Before Drug X", "After Drug X"),
        xlab = "Treatment",
        ylab = "Heart Rate (beats per minute)",
        main = "Effect of Drug X on Heart Rate",
        col = c("lightblue", "lightgreen"))

# ============================================================
# PART 13: 完整案例 - 鱼价格相关分析
# ============================================================

# 创建数据
fish_data <- data.frame(
  Type_fish = c("Cod", "Flounder", "Haddock", "Halibut", "Lobster", 
                "Mackerel", "Ocean Perch", "Salmon", "Scallops", 
                "Shrimp", "Sole", "Swordfish", "Tuna", "Whiting"),
  Price_1970 = c(12, 15, 18, 45, 85, 8, 10, 55, 120, 75, 35, 60, 25, 9),
  Price_1980 = c(28, 35, 42, 105, 195, 18, 22, 130, 280, 175, 82, 140, 58, 21)
)

# 描述性统计
summary(fish_data$Price_1970)
summary(fish_data$Price_1980)

# 正态性检验
shapiro.test(fish_data$Price_1970)
shapiro.test(fish_data$Price_1980)

# 相关分析
cor_fish <- cor.test(fish_data$Price_1970, fish_data$Price_1980, method = "pearson")
print(cor_fish)

# 散点图
plot(fish_data$Price_1970, fish_data$Price_1980,
     xlab = "Price in 1970 (cents/pound)",
     ylab = "Price in 1980 (cents/pound)",
     main = "Relationship Between Fish Prices in 1970 and 1980",
     pch = 19, col = "blue")
abline(lm(Price_1980 ~ Price_1970, data = fish_data), col = "red", lwd = 2)

# 添加r值
r_val <- round(cor_fish$estimate, 3)
text(20, 250, paste("r =", r_val), pos = 4)

# ============================================================
# 快速参考卡 (Quick Reference)
# ============================================================
# 
# 场景                        | 检验方法              | R函数
# ---------------------------|----------------------|------------------
# 同一组前后比较 (配对)        | Paired t-test        | t.test(..., paired=TRUE)
# 两独立组比较                | Independent t-test   | t.test(y ~ group)
# 三组或以上比较              | One-way ANOVA        | aov(y ~ group)
# 两连续变量关系              | Correlation          | cor.test(x, y)
# 配对数据(非正态)            | Wilcoxon signed-rank | wilcox.test(..., paired=TRUE)
# 两组(非正态)                | Mann-Whitney U       | wilcox.test(y ~ group)
# 多组(非正态)                | Kruskal-Wallis       | kruskal.test(y ~ group)
# ============================================================

cat("\n=== R Template Loaded Successfully ===\n")
cat("Good luck with your BIOS203 exam!\n")
