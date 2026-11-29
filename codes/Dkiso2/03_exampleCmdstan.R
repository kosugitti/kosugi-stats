# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「ベイジアンアプローチと確率的プログラミング1」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード5.2 環境の準備と共通部分 ----------------------------------------

rm(list = ls())
library(tidyverse)
library(bayesplot)
# データ
x <- c(-27.020, 3.570, 8.191, 9.898, 9.603, 9.945, 10.056)
source("00_Appendix2_functions.R")  ## サイトで追記: 上の rm(list = ls()) で補助関数も消えるので読み直す

# コード5.3 cmdstanrパッケージによる呼び出し ------------------------------

library(cmdstanr)
model <- cmdstan_model("sevenScientist.stan")
fit1cmdstan <- model$sample(
  data = list(Y = x),
  chains = 4,
  parallel_chains = 4
)
sample <- fit1cmdstan$draws() %>%
  posterior::as_draws_df() %>%
  as_tibble()

# コード5.4 トレースプロットの描画 ---------------------------------------

fit1cmdstan$draws("mu") %>% bayesplot::mcmc_trace()

# コード5.5 cmdstanrパッケージによるオプション指定 ---------------------------

fit1cmdstan <- model$sample(
  data = list(Y = x),
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 4000
)

# コード5.6 stanの結果を準備し関数に与える ---------------------------------

fit1cmdstan %>% MCMCtoDF() %>% MCMCsummary()
