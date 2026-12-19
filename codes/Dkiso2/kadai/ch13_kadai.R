# 心理学データ解析応用2 第13回 課題(配布コード) -----------------------------------
# 変化点と折線回帰(テキストの講「変化点と折線回帰」)
#
# このRコードは配布するものです。みなさんが書くのはStanコードのほうです。
# 1. このファイルを ch13_学籍番号_氏名.R という名前で保存し直す
# 2. Stanコードを書いて ch13_学籍番号_氏名.stan という名前で保存する
# 3. 下の stan_file の行を，自分のStanファイルの名前に書き換える
# 4. 新しいセッションで最初から最後まで実行し，エラーが出ないことを確かめる
# 5. .R と .stan の2つを提出する
#
# Stanコードの決まりごと(小問1)
# - 変化点の前後で傾きが変わる折れ線回帰のモデルを書く(授業の changePoint3.stan と同じ形)
# - data ブロックは L(データ数)，W(体重・長さLの実数の配列)，X(時間軸・長さLの実数の配列)を受け取る
# - 母数は，変化点 tau，切片 beta0(前後の2つ)，変化点の前の傾き beta1a，後の傾き beta1b，
#   誤差の標準偏差 sigma
# - tau の範囲は <lower=1,upper=L> とする(授業のコードのように <lower=100,upper=250> と
#   決め打ちにしない。この期間のデータは189件しかない)

# 準備 -------------------------------------------------------------------------
library(tidyverse)
library(cmdstanr)
## 補助関数集(MCMCtoDF・MCMCsummary・map_estimation)を同じフォルダに置いておく
source("00_Appendix2_functions.R")

## ここを自分のStanファイルの名前に書き換える
stan_file <- "ch13_学籍番号_氏名.stan"

# データ ---------------------------------------------------------------------
## Weight.csv を同じフォルダに置いておく
## 2016年3月1日から9月29日までの189件を使う
dat <- read_csv("Weight.csv", show_col_types = FALSE) %>%
  dplyr::filter(date >= "2016-03-01", date <= "2016-09-30") %>%
  dplyr::arrange(date) %>%
  ## 時間軸は「最初の日から何日たったか」
  dplyr::mutate(X = as.numeric(difftime(date, min(date), units = "days")))
NROW(dat)

dat %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_labels = "%m/%d")

dataSet <- list(
  L = NROW(dat),
  W = dat$weight,
  X = dat$X
)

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

mcmc <- fit %>% MCMCtoDF()
result <- mcmc %>% MCMCsummary()
result %>% print(n = Inf)

get_eap <- function(param) {
  return(as.numeric(result$EAP[result$name == param]))
}
ans2 <- c(
  beta1a_eap = get_eap("beta1a"),
  beta1b_eap = get_eap("beta1b"),
  tau_eap = get_eap("tau")
)
ans2

## tau は「何番目の観測か」を表す。EAPを丸めた番号の日付を見ておく
dat$date[round(ans2["tau_eap"])]

# 小問3：変化点は何月か ------------------------------------------------------------
## MCMCサンプルの1つ1つについて，tau が何月の観測にあたるかを調べる
tau_draws <- mcmc %>%
  filter(name == "tau") %>%
  pull(value)
tau_month <- format(dat$date[pmin(pmax(round(tau_draws), 1), NROW(dat))], "%m")
table(tau_month)

ans3 <- c(
  which_month = as.numeric(names(which.max(table(tau_month)))),
  tau_eap = mean(tau_draws),
  tau_lower = unname(quantile(tau_draws, 0.05)),
  tau_upper = unname(quantile(tau_draws, 0.95))
)
ans3

## 90%確信区間の両端の日付
dat$date[round(ans3[c("tau_lower", "tau_upper")])]

## 区間の幅が日数にしてどれくらいあるかを見て，変化点が何月に起きたといえるか，
## 日付まで特定できるかどうかを考えて，コメントとしてここに書いておくこと(採点はしません)
