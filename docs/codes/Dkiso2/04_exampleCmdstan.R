# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「モデリングの目から見た検定1；二群の平均値の差」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード6.3 帰無仮説検定のコード ----------------------------------------

groupA <- c(30, 50, 70, 90, 60, 50, 70, 60)
groupB <- c(20, 40, 60, 40, 40, 50, 40, 30)
## t検定
t.test(groupA, groupB, var.equal = TRUE)

## ---- テキストの出力と図(サイトで追記) ----
## MCMCの結果6.1 二群の平均値のモデル(コード6.1)で推定した結果
## コード6.1を ttest01.stan という名前で保存しておく
## MCMCは乱数なので，数値はテキストと少しずれる
model1 <- cmdstanr::cmdstan_model("ttest01.stan")
dataSet <- list(X1 = groupA, X2 = groupB, N1 = 8, N2 = 8)
fit1 <- model1$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000
)
fit1 %>%
  MCMCtoDF() %>%
  MCMCsummary()

## Rの出力6.2 Welchの補正の例
t.test(groupA, groupB, var.equal = FALSE)

# コード6.5 帰無仮説検定のコード ----------------------------------------

groupA <- c(30, 50, 70, 90, 60, 50, 70, 60)
groupB <- c(30, 45, 60, 40, 60, 50, 40, 30)
## t検定
t.test(groupA, groupB, var.equal = FALSE)

## ---- テキストの出力と図(サイトで追記) ----
## 図6.2 二つの平均値パラメータの事後分布
## 同じモデル(ttest01.stan)をこのデータで推定し直す
dataSet <- list(X1 = groupA, X2 = groupB, N1 = 8, N2 = 8)
fit1 <- model1$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000
)
## 色の付いた帯が80%確信区間，裾は99%まで，縦線はEAP
fit1$draws(c("mu1", "mu2")) %>%
  bayesplot::mcmc_areas(prob = 0.8, prob_outer = 0.99, point_est = "mean")

## MCMCの結果6.2 分散が異なるモデル(コード6.4)に生成量(コード6.6)を足して推定した結果
## コード6.1の data ブロック，コード6.4の parameters・model ブロック，コード6.6の generated quantities ブロックを
## つなげて ttest02.stan という名前で保存しておく
model2 <- cmdstanr::cmdstan_model("ttest02.stan")
fit2 <- model2$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000
)
## FLG の EAP が「差 diff が5点より大きい確率」になる
fit2 %>%
  MCMCtoDF() %>%
  MCMCsummary()
