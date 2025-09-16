library(texreg)
library(dplyr)

# データの読み込み
df <- read.csv("ambulance.csv", fileEncoding = "UTF-8")
df <- df |> mutate(
  PopulationUnder65 = Population - PopulationOver65,
  Over65Ratio=PopulationOver65/Population
)

print(df)

# 有意水準の設定
stars <- c(0.01, 0.05, 0.1)


cor(df$Dispatch,df$Over65Ratio)|>print()
# 搬送人数について回帰分析
cat("搬送人数について回帰分析")
res1 <- lm(data = df, Dispatch ~ PopulationOver65 + PopulationUnder65 + Year)

res2 <- lm(data = df, Dispatch ~ PopulationOver65 + PopulationUnder65)

res3 <- lm(data=df,Dispatch ~ Over65Ratio)

plot(df$Dispatch,df$Over65Ratio)
png("plot.png")
plot(df$Dispatch,df$Over65Ratio)
dev.off()

list(res1, res2,res3) |> screenreg(stars = stars) |> print()
