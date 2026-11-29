# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「モデリングの目から見た検定3；多群の平均値差モデル」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード8.6 三群の平均値の比較 -----------------------------------------

Example <- matrix(c(6, 6, 5, 5, 7, 4, 7, 6, 4, 3, 4, 6),
                  ncol = 4, byrow = T)
dataSet <- list(Lv = 3, N = 4, X = Example)

## ---- テキストの出力と図(サイトで追記) ----
## MCMCの結果8.1 三群の平均値の比較
## コード8.5(群の数を一般化したコード)を BetweenAnova.stan という名前で保存しておく
## MCMCは乱数なので，数値はテキストと少しずれる
modelA <- cmdstanr::cmdstan_model("BetweenAnova.stan")
fit <- modelA$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000
)
fit %>%
  MCMCtoDF() %>%
  MCMCsummary()

# コード8.8 リバースエンジニアリング --------------------------------------

N <- 100
Lv <- 5
gm <- 50
sig <- 3

raw_effect <- runif(Lv - 1, -10, 10)
effect <- c(raw_effect, 0 - sum(raw_effect))
mu <- gm + effect

X <- rnorm(N * Lv, mu, sig)
dat <- data.frame(
  Idx = rep(1:Lv, times = N),
  value = X
)

modelC <- cmdstanr::cmdstan_model("BetweenAnova2.stan")
dataSet <- list(Lv = Lv, L = NROW(dat), idx = dat$Idx, X = dat$value)
