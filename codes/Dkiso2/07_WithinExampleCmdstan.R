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

# コード9.4 対応ある二群の仮想データ・整然版 ----------------------------------

## ...  (テキストで省略している部分)
X <- mvrnorm(N, mu, SIG)
tidy_data <- X %>%
  as.data.frame() %>%  as_tibble() %>%
  rename(pre = V1, post = V2) %>%
  rowid_to_column("ID") %>%
  pivot_longer(-ID) %>%
  mutate(cond = if_else(name == "pre", 1, 2))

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
