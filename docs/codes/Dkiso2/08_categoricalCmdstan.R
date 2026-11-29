# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「モデリングの目から見た検定5；カテゴリカル分布をつかって」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード10.2 多項分布のパラメータ推定 -------------------------------------

model <- cmdstanr::cmdstan_model("categorical1.stan")
fit <- model$sample(
  data = list(K = 3, X = c(51, 45, 27)),
  chains = 4,
  parallel_chains = 4,
  refresh = 500
)

## ---- テキストの出力と図(サイトで追記) ----
## 推定結果の要約
fit %>%
  MCMCtoDF() %>%
  MCMCsummary()

## 図10.1 比率ベクトルの推定結果(濃い帯は50%確信区間，縦線は中央値)
bayesplot::mcmc_areas(fit$draws("pi"))
