# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「確率的プログラミング；項目反応理論」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード14.4 IRTのコード ------------------------------------------

dat <- read_csv("IRTsample.csv")
model_1pl <- cmdstan_model("oneParameter.stan")
model_2pl <- cmdstan_model("twoParameters.stan")
model_3pl <- cmdstan_model("threeParameters.stan")

dataSet <- list(N = NROW(dat), M = NCOL(dat), resp = as.matrix(dat))
fit1 <- model_1pl$sample(data = dataSet, chains = 4, parallel_chains = 4)
fit2 <- model_2pl$sample(data = dataSet, chains = 4, parallel_chains = 4)
fit3 <- model_3pl$sample(data = dataSet, chains = 4, parallel_chains = 4)

## ---- テキストの出力と図(サイトで追記) ----
## 図14.1 1，2，3パラメータロジスティックモデル
## 3つの項目の困難度は1，-1，2。2PLでは識別力を1，0.8，1.2に，3PLではさらに当て推量を0，0.2，0.3にする
icc <- function(theta, a = 1, b = 0, c = 0) {
  return(c + (1 - c) / (1 + exp(-1.7 * a * (theta - b))))
}
item.set <- tibble(item = c("項目1", "項目2", "項目3"),
                   a = c(1, 0.8, 1.2), b = c(1, -1, 2), c = c(0, 0.2, 0.3))
expand_grid(item.set, theta = seq(-4, 4, length.out = 200)) %>%
  mutate(`1PL` = icc(theta, b = b),
         `2PL` = icc(theta, a = a, b = b),
         `3PL` = icc(theta, a = a, b = b, c = c)) %>%
  pivot_longer(c(`1PL`, `2PL`, `3PL`), names_to = "model", values_to = "pass") %>%
  ggplot(aes(x = theta, y = pass, color = item)) +
  geom_line() +
  facet_wrap(~model, ncol = 1)

## 表14.1 それぞれのパラメータ推定値(EAP)
## 被験者母数と prob が多くて MCMCtoDF() では重いので，$summary() で項目母数だけを要約する(mean が EAP)
est.tbl <- tibble(
  Qid = 1:NCOL(dat),
  b_1PL = fit1$summary("b")$mean,
  a_2PL = fit2$summary("a")$mean,
  b_2PL = fit2$summary("b")$mean,
  a_3PL = fit3$summary("a")$mean,
  b_3PL = fit3$summary("b")$mean,
  c_3PL = fit3$summary("c")$mean
)
est.tbl

## 図14.3 推定値を使って描いた各モデルのICC
expand_grid(est.tbl, theta = seq(-4, 4, length.out = 200)) %>%
  mutate(`1PL` = icc(theta, b = b_1PL),
         `2PL` = icc(theta, a = a_2PL, b = b_2PL),
         `3PL` = icc(theta, a = a_3PL, b = b_3PL, c = c_3PL)) %>%
  pivot_longer(c(`1PL`, `2PL`, `3PL`), names_to = "model", values_to = "y") %>%
  ggplot(aes(x = theta, y = y, color = as.factor(Qid))) +
  geom_line() +
  facet_wrap(~model, ncol = 1) +
  labs(color = "Qid")

## 出力14.1 整然データになったテストデータ(コード14.6と同じ変形を，欠測を入れる前に見たもの)
dat %>%
  rowid_to_column("Pid") %>%
  pivot_longer(-Pid) %>%
  mutate(Qid = str_extract(name, pattern = "\\d+") %>% as.numeric()) %>%
  select(Pid, Qid, value) %>%
  head(20)

# コード14.6 tidyデータにしてわざと欠測値を与える -----------------------------

# 配布データは500名ぶんある。そのまま推定すると被験者母数が500個になり
# 時間がかかるので，ここでは先頭200名だけを使う
dat <- head(dat, 200)

dat.tmp <- dat %>%
  rowid_to_column("Pid") %>%
  pivot_longer(-Pid) %>%
  mutate(Qid = str_extract(name, pattern = "\\d+") %>% as.numeric()) %>%
  dplyr::select(Pid,Qid,value)

# わざと欠測値を与える
dat.tmp$value[1] <- NA
dat.tmp$value[11:13] <- NA

## ---- テキストの出力と図(サイトで追記) ----
## 出力14.2 わざと欠測値を与えた整然データ(先頭20行)
dat.tmp %>% head(20)

# コード14.7 データセットを作って推定する -----------------------------------

# 欠測値を消したデータセットにする
dat.tmp <- na.omit(dat.tmp)

dataSet <- list(
  L = NROW(dat.tmp), N = max(dat.tmp$Pid), M = max(dat.tmp$Qid),
  Pid = dat.tmp$Pid, Qid = dat.tmp$Qid,
  resp = dat.tmp$value
)

model_2pl_ver2 <- cmdstan_model("twoParameters2.stan")
fit2.2 <- model_2pl_ver2$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4
)

## ---- テキストの出力と図(サイトで追記) ----
## MCMCの結果14.1 被験者1から3の能力値(1人目は1問，2人目は3問が欠測，3人目は欠測なし)
fit2.2 %>%
  MCMCtoDF() %>%
  filter(name %in% c("theta[1]", "theta[2]", "theta[3]")) %>%
  MCMCsummary()
