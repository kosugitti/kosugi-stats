# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「一般化線形モデル」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード11.2 一般線形モデルを実行するコード ----------------------------------

dat <- read_csv("BaseballDecade.csv") %>% filter(Year == "2020年度")
dataSet <- list(N = NROW(dat), Y = dat$height, X = dat$weight)
## cmdstanrで実行する場合
modelC <- cmdstan_model("LM.stan")
fit <- modelC$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 2000
)
## 事後予測を取り出す
predY <- fit$draws("predY", format = "matrix")
# 事後予測分布の描画
bayesplot::ppc_dens_overlay(y = dataSet$Y, yrep = predY[1:10, ])
bayesplot::ppc_intervals(
    y = dataSet$Y,
    yrep = predY,
    x = dataSet$X,
    prob = 0.5,
    prob_outer = 0.95
)

# コード11.4 ロジスティック回帰分析を実行するRコード -----------------------------

dat2 <- dat %>%
  dplyr::mutate(Pitcher = if_else(position == "投手", 0, 1)) %>%
  dplyr::filter(salary > 5000) %>%
  dplyr::select(Games, Pitcher) %>%
  na.omit()

model <- cmdstanr::cmdstan_model("cmdstan/logistic.stan")
dataSet <- list(N = NROW(dat2), Y = dat2$Pitcher, X = dat2$Games)

fit.logistic <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000
)

## 簡易表示
fit.logistic$print(c("beta0", "beta1"))
