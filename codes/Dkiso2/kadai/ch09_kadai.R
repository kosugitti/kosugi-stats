# 心理学データ解析応用2 第9回 課題(配布コード) -----------------------------------
# 一般化線形モデル(テキスト第11講)
#
# このRコードは配布するものです。みなさんが書くのはStanコードのほうです。
# 1. このファイルを ch09_学籍番号_氏名.R という名前で保存し直す
# 2. Stanコードを書いて ch09_学籍番号_氏名.stan という名前で保存する
# 3. 下の stan_file の行を，自分のStanファイルの名前に書き換える
# 4. 新しいセッションで最初から最後まで実行し，エラーが出ないことを確かめる
# 5. .R と .stan の2つを提出する
#
# Stanコードの決まりごと(小問1)
# - data ブロックは N(人数)，長さNの整数の配列 AB(打数)と Hit(安打数)，
#   長さNの実数の配列 X(標準化した年俸)を受け取る
# - 母数は切片 beta0 と傾き beta1 の2つ
# - 安打数は「打数 AB のうち Hit 本」の二項分布に従い，その確率をロジットリンクで
#   beta0 + beta1 * X から作る(授業のロジスティック回帰 logistic.stan にならう)

# 準備 -------------------------------------------------------------------------
library(tidyverse)
library(cmdstanr)
## 補助関数集(MCMCtoDF・MCMCsummary・map_estimation)を同じフォルダに置いておく
source("00_Appendix2_functions.R")

## ここを自分のStanファイルの名前に書き換える
stan_file <- "ch09_学籍番号_氏名.stan"

# データ ---------------------------------------------------------------------
## BaseballDecade.csv を同じフォルダに置いておく
dat <- read_csv("BaseballDecade.csv") %>%
  filter(Year == "2020年度")

## 野手だけにし，打数・安打数・年俸を取り出す。年俸は標準化する
dat3 <- dat %>%
  filter(position != "投手") %>%
  select(AtBats, Hit, salary) %>%
  na.omit() %>%
  mutate(salary.z = (salary - mean(salary)) / sd(salary))

dataSet <- list(N = nrow(dat3), AB = dat3$AtBats, Hit = dat3$Hit,
                X = dat3$salary.z)

# 小問1：モデルのコンパイル ------------------------------------------------------
model <- cmdstanr::cmdstan_model(stan_file)
model$check_syntax()

# 小問2：推定と報告 --------------------------------------------------------------
fit <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000
)

## MCMCサンプルを整然データにし，90%確信区間で要約する
mcmc <- fit %>% MCMCtoDF()
result <- mcmc %>%
  filter(name %in% c("beta0", "beta1")) %>%
  MCMCsummary(prob = 0.90)
result

get_value <- function(param, column) {
  return(as.numeric(result[[column]][result$name == param]))
}
ans2 <- c(
  beta0_eap = get_value("beta0", "EAP"),
  beta0_lower = get_value("beta0", "L90"),
  beta0_upper = get_value("beta0", "U90"),
  beta1_eap = get_value("beta1", "EAP"),
  beta1_lower = get_value("beta1", "L90"),
  beta1_upper = get_value("beta1", "U90")
)
ans2

# 小問3：打率の差と，正の効果をもつ確率 ----------------------------------------------
## 1回のサンプルごとに beta0 と beta1 を横に並べる(1行が1回のサンプル)
w <- mcmc %>%
  filter(name %in% c("beta0", "beta1")) %>%
  pivot_wider(names_from = name, values_from = value)

## 年俸が平均の選手(X=0)と，1標準偏差高い選手(X=1)の打率
## 線形モデルの値をロジスティック関数(plogis)で確率に戻す
rate0 <- plogis(w$beta0)
rate1 <- plogis(w$beta0 + w$beta1)

ans3 <- c(
  avg_rate = mean(rate0),
  rate_1sd = mean(rate1),
  rate_diff = mean(rate1 - rate0),
  p_beta1_positive = mean(w$beta1 > 0)
)
ans3

## 「年俸が高い選手ほど打率が高い」といえるか，その差は実際に意味のある大きさか，
## を考えて，コメントとしてここに書いておくこと(採点はしません)
