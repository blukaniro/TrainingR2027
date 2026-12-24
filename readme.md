R統計
===

コードは原則としてbase Rで実行できる．

# 読み込みとデータの確認・変換
```r
d001 <- read.table("001.txt", header = TRUE)

d001
print(d001)
head(d001)
dim(d001)

d001$Treatment <- as.factor(d001$Treatment)
d001$Rep <- as.factor(d001$Rep)
d001$Treatment
d001$Rep
levels(d001$Treatment)
levels(d001$Rep)
```

# 統計量
```r
mean(d001$SDW)
sd(d001$SDW)
d001_A <- subset(d001, Treatment=="A")
mean(d001_A$SDW)
sd(d001_A$SDW)

treatment_mean <- tapply(d001$SDW, d001$Treatment, mean, na.rm = TRUE)
treatment_sd <- tapply(d001$SDW, d001$Treatment, sd, na.rm = TRUE)
treatment_n <- tapply(!is.na(d001$SDW), d001$Treatment, sum)
treatment_se <- treatment_sd/sqrt(treatment_n)
treatment_summary<-data.frame(
  Treatment = names(treatment_mean),
  mean = treatment_mean,
  sd = treatment_sd,
  se = treatment_se
  )
treatment_summary
```

# 箱ひげ図と個々の値
```r
boxplot(SDW ~ Treatment, data = d001)
stripchart(
  SDW ~ Treatment,
  data = d001,
  vertical = TRUE,
  method = "jitter",
  pch = 16,
  add = TRUE
)
```

# 散布図
```r
d004 <- read.table("004.txt", header = T)
d004
pairs(d004[,2:4], pch = 16)
pairs(d004[c("pH", "TC", "TN")], pch = 16)
plot(
  d004$TN,
  d004$TC,
  pch = 16,
  xlab = "Total nitrogen",
  ylab = "Total carbon"
)
text(d004$TN, d004$TC, labels = d004$District, pos = 3, cex = 0.7)
```

# Anscombe's quartet
[アンスコムの例](https://ja.wikipedia.org/wiki/アンスコムの例)

---
# Fisher の三原則

- 反復（replication）
- 無作為化（randomization）
- 局所管理（local control）

# 圃場配置図
![圃場配置図](plot.jpg)

- 乱塊法（randomized block design）
- 分割区法（split-plot design）
- 二方分割法（strip-plot design）

# 一元配置ANOVA
```r
# 完全無作為化法
model_crd <- aov(SDW ~ Treatment, data = d001)
summary(model_crd)

# 乱塊法
model_rcbd <- aov(SDW ~ Rep + Treatment, data = d001)
summary(model_rcbd)
```

# 二元配置ANOVA
```r
d002 <- read.table("002.txt",header = T)
model_two_way <- aov(
  SDW ~ Rep + Limitation * Inoculation,
  data = d002
)
summary(model_two_way)

model_two_way_long <- aov(
  SDW ~ Rep + Limitation + Inoculation + Limitation:Inoculation,
  data = d002
)
summary(model_two_way_long)
```

# 三元配置ANOVA
```r
d003 <- read.table("003.txt", header = T)
model_three_way <- aov(
  RLD ~ Rep + Var * Limitation * Inoculation,
  data = d003
)
summary(model_three_way)
```

# 分割区法と二方分割区法
```r
# 分割区法
model_split_plot <- aov(
  SDW ~ Limitation * Inoculation + Error(Rep / Limitation),
  data = d002
)
summary(model_split_plot)

# 二方分割法（strip-plot design）
model_strip_plot <- aov(
  SDW ~ Limitation * Inoculation +
    Error(Rep / (Limitation * Inoculation)),
  data = d002
)
summary(model_strip_plot)
```

# 多重比較
有意水準5%の検定を多数繰り返すと，すべての帰無仮説が正しくても，少なくとも一つを誤って棄却する確率が高くなるので補正が必要

# Tukey法
```r
d001 <- read.table("001.txt", header = T)
model_crd <- aov(SDW ~ Treatment, data = d001)
tukey_crd <- TukeyHSD(model_crd, which = "Treatment")
tukey_crd

model_rcbd <- aov(SDW ~ Rep + Treatment, data = d001)
tukey_rcbd <- TukeyHSD(model_rcbd, which = "Treatment")
tukey_rcbd
```

---
# 相関
図示は手前でやった
```r
d004 <- read.table("004.txt", header = T)
soil_variables <- d004[c("pH", "TC", "TN")]
cor_summary <- round(cor(soil_variables, use = "complete.obs", method = "pearson"), 3)
cor_summary
```

# 相関係数を検定
```r
cor_test_result <- cor.test(
  d004$TC,
  d004$TN,
  method = "pearson"
)
cor_test_result
```

# 単回帰
```r
# 単回帰
model_simple <- lm(TC ~ TN, data = d004)
summary(model_simple)

# 回帰直線
plot(
  d004$TN,
  d004$TC,
  pch = 16,
  xlab = "Total nitrogen (TN)",
  ylab = "Total carbon (TC)"
)
abline(model_simple, col = "red", lwd = 2)
```

# 重回帰
```r
model_multiple <- lm(TC ~ TN + pH, data = d004)
summary(model_multiple)
```
重回帰では多重共線性の問題がある

# 標準化
```r
d004_standardized <- as.data.frame(
  scale(d004[c("TC", "TN", "pH")])
)
model_standardized <- lm(
  TC ~ TN + pH,
  data = d004_standardized
)
summary(model_standardized)
```
