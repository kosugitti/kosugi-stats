# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「モデリングの目から見た検定4；対応のある群の比較」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード9.3 対応ある二群の仮想データ --------------------------------------

mu <- c(50,50)
sd1 <- 10
sd2 <- 5
rho <- 0.7
SIG <- matrix(ncol=2,nrow=2)
SIG[1,1] <- sd1 * sd1
SIG[2,2] <- sd2 * sd2
SIG[1,2] <- sd1 * sd2 * rho
SIG[2,1] <- sd1 * sd2 * rho
N <- 100
library(MASS)
X <- mvrnorm(N,mu,SIG)
# Stanに与えるデータセット
dataSet <- list(N=N, X=X)

## ---- テキストの出力と図(サイトで追記) ----
## MCMCの結果9.1 対応ある二群の仮想データを推定した結果
## テキストのコード9.1(対応ある二群のデータ生成モデル)を paired.stan という名前で保存しておく
## 乱数で作ったデータなので，数値はテキストと少しずれる
model <- cmdstanr::cmdstan_model("paired.stan")
fit <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4
)
fit %>%
  MCMCtoDF() %>%
  MCMCsummary()

# コード9.4 対応ある二群の仮想データ・整然版 ----------------------------------

## ...  (テキストで省略している部分)
X <- mvrnorm(N, mu, SIG)
tidy_data <- X %>%
  as.data.frame() %>%  as_tibble() %>%
  rename(pre = V1, post = V2) %>%
  rowid_to_column("ID") %>%
  pivot_longer(-ID) %>%
  mutate(cond = if_else(name == "pre", 1, 2))

## ---- テキストの出力と図(サイトで追記) ----
## Rの出力9.1 対応ある二群の仮想データ・整然版(pivot_longer まで進めた段階＝cond 列を作る前)
## MASS パッケージの select と名前がぶつかるので dplyr::select と書く
tidy_data %>%
  dplyr::select(ID, name, value)

# コード9.6 整然データ対応版 ------------------------------------------

dat_raw <- data.frame(ID = 1:4,
                      period1 = c(10,9,4,7),
                      period2 = c(5,4,2,3),
                      period3 = c(9,5,3,5))
# 整然データにする
tidy_dat <- dat_raw %>%
  pivot_longer(-ID) %>%
  mutate(name = as.factor(name) %>% fct_relevel("period1","period2")) %>%
  mutate(cond = as.numeric(name))
