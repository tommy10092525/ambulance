library(texreg)
library(dplyr)
## 重回帰分析スクリプト
## 目的: 2021-2023年データで65歳以上比率が救急車出動・搬送数に影響を与えるか検討

required_pkgs <- c("texreg", "dplyr", "ggplot2", "sandwich", "lmtest", "broom")
for (p in required_pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
library(texreg)
library(dplyr)
library(ggplot2)
library(sandwich)
library(lmtest)
library(broom)

# データの読み込み（UTF-8）
df <- read.csv("ambulance.csv", fileEncoding = "UTF-8")

# 年齢比率などを計算
df <- df |> mutate(
  PopulationUnder65 = Population - PopulationOver65,
  Over65Ratio = PopulationOver65 / Population,
  Under65Ratio = PopulationUnder65 / Population,
  Year = as.factor(Year),
  Prefecture = as.factor(Prefecture)
)

print(head(df, 6))

# 基本的な相関チェック
cat("Correlation: Over65Ratio vs Dispatch\n")
print(cor(df$Over65Ratio, df$Dispatch))
cat("Correlation: Over65Ratio vs Conveyed\n")
print(cor(df$Over65Ratio, df$Conveyed))

# モデル定義
# 目的変数: Dispatch / Conveyed
# 説明変数: Over65Ratio, Population を主要コントロール、Yearを固定効果として導入
res_dispatch <- lm(Dispatch ~ Over65Ratio + Population + Year, data = df)
res_dispatch_pref <- lm(Dispatch ~ Over65Ratio + Population + Year + Prefecture, data = df)

res_conveyed <- lm(Conveyed ~ Over65Ratio + Population + Year, data = df)
res_conveyed_pref <- lm(Conveyed ~ Over65Ratio + Population + Year + Prefecture, data = df)

# ロバスト標準誤差 (HC1)
coeftest_dispatch <- coeftest(res_dispatch, vcov. = vcovHC(res_dispatch, type = "HC1"))
coeftest_dispatch_pref <- coeftest(res_dispatch_pref, vcov. = vcovHC(res_dispatch_pref, type = "HC1"))

coeftest_conveyed <- coeftest(res_conveyed, vcov. = vcovHC(res_conveyed, type = "HC1"))
coeftest_conveyed_pref <- coeftest(res_conveyed_pref, vcov. = vcovHC(res_conveyed_pref, type = "HC1"))

# 結果をコンソールに表示
cat('\n=== Dispatch model (no Prefecture FE) ===\n')
print(summary(res_dispatch))
print(coeftest_dispatch)

cat('\n=== Dispatch model (with Prefecture FE) ===\n')
print(summary(res_dispatch_pref))
print(coeftest_dispatch_pref)

cat('\n=== Conveyed model (no Prefecture FE) ===\n')
print(summary(res_conveyed))
print(coeftest_conveyed)

cat('\n=== Conveyed model (with Prefecture FE) ===\n')
print(summary(res_conveyed_pref))
print(coeftest_conveyed_pref)

# screenreg でまとめて表示（任意）
stars <- c(0.01, 0.05, 0.1)
# screenreg の出力が非常に長くなるため、ここではコメントアウトします。
# list(res_dispatch, res_dispatch_pref, res_conveyed, res_conveyed_pref) |> screenreg(stars = stars) |> print()

# プロット: Over65Ratio と Dispatch/Conveyed の散布図 + 線形回帰線
png("dispatch_vs_over65.png", width = 900, height = 600)
ggplot(df, aes(x = Over65Ratio, y = Dispatch, color = Year)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Dispatch vs Over65Ratio", x = "Proportion 65+", y = "Dispatch") +
  theme_minimal()
dev.off()

png("conveyed_vs_over65.png", width = 900, height = 600)
ggplot(df, aes(x = Over65Ratio, y = Conveyed, color = Year)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Conveyed vs Over65Ratio", x = "Proportion 65+", y = "Conveyed") +
  theme_minimal()
dev.off()

# モデル結果の簡易出力をテキストファイルに保存
sink("model_summaries.txt")
cat('Dispatch model (no Prefecture FE)\n')
print(summary(res_dispatch))
cat('\nDispatch model (with Prefecture FE)\n')
print(summary(res_dispatch_pref))
cat('\nConveyed model (no Prefecture FE)\n')
print(summary(res_conveyed))
cat('\nConveyed model (with Prefecture FE)\n')
print(summary(res_conveyed_pref))
sink()

cat('\nAnalysis finished. Outputs: dispatch_vs_over65.png, conveyed_vs_over65.png, model_summaries.txt\n')

## --- 追加分析：人口当たり率、クラスタSE、VIF  ---

## 目的変数を人口10万人当たりの発生率に変換
df <- df |> mutate(
  Dispatch_per100k = Dispatch / Population * 100000,
  Conveyed_per100k = Conveyed / Population * 100000
)

# 追加パッケージ（VIF用の car）
if (!requireNamespace("car", quietly = TRUE)) install.packages("car", repos = "https://cloud.r-project.org")
library(car)

# 回帰：人口当たり率を目的変数に（都道府県FE あり/なし）
res_d_rate <- lm(Dispatch_per100k ~ Over65Ratio + Year + Population, data = df)
res_d_rate_pref <- lm(Dispatch_per100k ~ Over65Ratio + Year + Population + Prefecture, data = df)

res_c_rate <- lm(Conveyed_per100k ~ Over65Ratio + Year + Population, data = df)
res_c_rate_pref <- lm(Conveyed_per100k ~ Over65Ratio + Year + Population + Prefecture, data = df)

# VIF（FEなしモデル）
vif_d <- tryCatch(vif(res_d_rate), error = function(e) NULL)
vif_c <- tryCatch(vif(res_c_rate), error = function(e) NULL)

# クラスタ標準誤差（Prefectureでクラスタ）
# sandwich::vcovCL を使用。cluster 引数はモデル行数と合わせる。
cluster_var <- df$Prefecture
vcovclus_d_rate <- vcovCL(res_d_rate, cluster = cluster_var)
vcovclus_d_rate_pref <- vcovCL(res_d_rate_pref, cluster = cluster_var)
vcovclus_c_rate <- vcovCL(res_c_rate, cluster = cluster_var)
vcovclus_c_rate_pref <- vcovCL(res_c_rate_pref, cluster = cluster_var)

coeftest_d_rate_hc <- coeftest(res_d_rate, vcov. = vcovHC(res_d_rate, type = "HC1"))
coeftest_d_rate_cl <- coeftest(res_d_rate, vcov. = vcovclus_d_rate)

coeftest_d_rate_pref_hc <- coeftest(res_d_rate_pref, vcov. = vcovHC(res_d_rate_pref, type = "HC1"))
coeftest_d_rate_pref_cl <- coeftest(res_d_rate_pref, vcov. = vcovclus_d_rate_pref)

coeftest_c_rate_hc <- coeftest(res_c_rate, vcov. = vcovHC(res_c_rate, type = "HC1"))
coeftest_c_rate_cl <- coeftest(res_c_rate, vcov. = vcovclus_c_rate)

coeftest_c_rate_pref_hc <- coeftest(res_c_rate_pref, vcov. = vcovHC(res_c_rate_pref, type = "HC1"))
coeftest_c_rate_pref_cl <- coeftest(res_c_rate_pref, vcov. = vcovclus_c_rate_pref)

# 結果をファイル出力
sink("model_summaries_extended.txt")
cat("=== Dispatch per100k (no Prefecture FE) ===\n")
print(summary(res_d_rate))
cat("(HC1 SE)\n")
print(coeftest_d_rate_hc)
cat("(Clustered SE by Prefecture)\n")
print(coeftest_d_rate_cl)
cat('\nVIF (no FE)\n')
print(vif_d)

cat("=== Dispatch per100k (with Prefecture FE) ===\n")
print(summary(res_d_rate_pref))
cat("(HC1 SE)\n")
print(coeftest_d_rate_pref_hc)
cat("(Clustered SE by Prefecture)\n")
print(coeftest_d_rate_pref_cl)

cat("=== Conveyed per100k (no Prefecture FE) ===\n")
print(summary(res_c_rate))
cat("(HC1 SE)\n")
print(coeftest_c_rate_hc)
cat("(Clustered SE by Prefecture)\n")
print(coeftest_c_rate_cl)
cat('\nVIF (no FE)\n')
print(vif_c)

cat("=== Conveyed per100k (with Prefecture FE) ===\n")
print(summary(res_c_rate_pref))
cat("(HC1 SE)\n")
print(coeftest_c_rate_pref_hc)
cat("(Clustered SE by Prefecture)\n")
print(coeftest_c_rate_pref_cl)
sink()

# プロット: population-adjusted rates と Over65Ratio
png("dispatch_rate_vs_over65.png", width = 900, height = 600)
ggplot(df, aes(x = Over65Ratio, y = Dispatch_per100k, color = Year)) +
  geom_point() + geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Dispatch per100k vs Over65Ratio", x = "Proportion 65+", y = "Dispatch per100k") +
  theme_minimal()
dev.off()

png("conveyed_rate_vs_over65.png", width = 900, height = 600)
ggplot(df, aes(x = Over65Ratio, y = Conveyed_per100k, color = Year)) +
  geom_point() + geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Conveyed per100k vs Over65Ratio", x = "Proportion 65+", y = "Conveyed per100k") +
  theme_minimal()
dev.off()

cat('\nExtended analysis finished. Outputs: model_summaries_extended.txt, dispatch_rate_vs_over65.png, conveyed_rate_vs_over65.png\n')
