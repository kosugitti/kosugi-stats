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

# コード6.4 二群の平均値のモデルで推定するコード --------------------------------

model1 <- cmdstanr::cmdstan_model("ttest01.stan")
dataSet <- list(X1 = groupA, X2 = groupB, N1 = 8, N2 = 8)
fit1 <- model1$sample(
  data = dataSet,
  chains = 4,
  iter_sampling = 5000,
  iter_warmup = 1000,
  parallel_chains = 4,
  seed = 123
)
fit1 %>% MCMCtoDF() %>% MCMCsummary()

## ---- テキストの出力と図(サイトで追記) ----
## Rの出力6.2 Welchの補正の例(テキストではコンソールの写しだけを載せている)
t.test(groupA, groupB, var.equal = FALSE)

# コード6.6 帰無仮説検定のコード ----------------------------------------

groupA <- c(30, 50, 70, 90, 60, 50, 70, 60)
groupB <- c(30, 45, 60, 40, 60, 50, 40, 30)
## t検定
t.test(groupA, groupB, var.equal = FALSE)

# コード6.7 微妙な差のデータで推定し事後分布を描くコード ----------------------------

dataSet <- list(X1 = groupA, X2 = groupB, N1 = 8, N2 = 8)
fit2 <- model1$sample(
  data = dataSet,
  chains = 4,
  iter_sampling = 5000,
  iter_warmup = 1000,
  parallel_chains = 4,
  seed = 123
)
fit2$draws() %>%
  bayesplot::mcmc_areas(
    pars = c("mu1", "mu2"),
    prob = 0.8,        # 80%確信区間
    prob_outer = 0.99, # 両端は99%まで
    point_est = "mean"
  )

## ---- テキストの出力と図(サイトで追記) ----
## 本文の「1回目のサンプルは…，2回目のサンプルは…」は，1本目のチェインの最初の2つのMCMCサンプル
fit2$draws(c("mu1", "mu2"), format = "df") %>%
  as_tibble() %>%
  head(2)

# コード6.9 生成量を計算するモデルで推定するコード -------------------------------

model3 <- cmdstanr::cmdstan_model("ttest03.stan")
fit3 <- model3$sample(
  data = dataSet,
  chains = 4,
  iter_sampling = 5000,
  iter_warmup = 1000,
  parallel_chains = 4,
  seed = 123
)
fit3 %>% MCMCtoDF() %>% MCMCsummary()
