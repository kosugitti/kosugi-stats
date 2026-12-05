# 心理学データ解析応用2 第11回 課題(配布コード) -----------------------------------
# 混合分布モデル(テキスト第13講)
#
# このRコードは配布するものです。みなさんが書くのはStanコードのほうです。
# 1. このファイルを ch11_学籍番号_氏名.R という名前で保存し直す
# 2. Stanコードを書いて ch11_学籍番号_氏名.stan という名前で保存する
# 3. 下の stan_file の行を，自分のStanファイルの名前に書き換える
# 4. 新しいセッションで最初から最後まで実行し，エラーが出ないことを確かめる
# 5. .R と .stan の2つを提出する
#
# Stanコードの決まりごと(小問1)
# - data ブロックは K(成分の数＝2)，L(データの行数＝選手の人数)，
#   長さLの実数の配列 Y(年俸の対数)を受け取る
# - 母数は，データごとの所属確率 theta(長さKの simplex を L 個)，
#   成分の平均 mu(ラベルスイッチングを避けるため ordered 型・長さK)，
#   成分の標準偏差 sigma(0以上・長さK)の3つ
# - 周辺化消去には log_sum_exp を使い，target に足していく
# - generated quantities で，各選手がそれぞれの成分に入る確率を
#   prob_class(長さKのベクトルを L 個)という名前で出す(小問3で使う)
#   (授業の混合正規モデル latent.stan にならう)

# 準備 -------------------------------------------------------------------------
library(tidyverse)
library(cmdstanr)
## 補助関数集(MCMCtoDF・MCMCsummary・map_estimation)を同じフォルダに置いておく
source("00_Appendix2_functions.R")

## ここを自分のStanファイルの名前に書き換える
stan_file <- "ch11_学籍番号_氏名.stan"

# データ ---------------------------------------------------------------------
## BaseballDecade.csv を同じフォルダに置いておく
## 2020年度のLionsの選手のうち，年俸が記録されている選手(51名)を年俸の順に並べる
dat.tmp <- read_csv("BaseballDecade.csv") %>%
  filter(Year == "2020年度", team == "Lions", !is.na(salary), salary > 0) %>%
  mutate(salary.log = log(salary)) %>%
  arrange(salary) %>%
  select(Name, position, salary, salary.log)
nrow(dat.tmp)

## まずヒストグラムで，2つの山が見えることを確かめておく
dat.tmp %>%
  ggplot(aes(x = salary.log)) +
  geom_histogram(binwidth = 0.35)

dataSet <- list(
  K = 2,
  L = nrow(dat.tmp),
  Y = dat.tmp$salary.log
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

## MCMCサンプルを整然データにし，90%確信区間で要約する
mcmc <- fit %>% MCMCtoDF()
result <- mcmc %>%
  filter(name %in% c("mu[1]", "mu[2]", "sigma[1]", "sigma[2]")) %>%
  MCMCsummary(prob = 0.90)
result

get_value <- function(param, column) {
  return(as.numeric(result[[column]][result$name == param]))
}
ans2 <- c(
  mu1_eap = get_value("mu[1]", "EAP"),
  mu1_lower = get_value("mu[1]", "L90"),
  mu1_upper = get_value("mu[1]", "U90"),
  mu2_eap = get_value("mu[2]", "EAP"),
  mu2_lower = get_value("mu[2]", "L90"),
  mu2_upper = get_value("mu[2]", "U90"),
  sigma1_eap = get_value("sigma[1]", "EAP"),
  sigma2_eap = get_value("sigma[2]", "EAP")
)
ans2

# 小問3：年俸の高い方の成分に入る確率 ------------------------------------------------
## 各選手が mu[2] の側(年俸の高い方)に入る確率＝ prob_class[l,2] の平均(EAP)
L <- dataSet$L
p_high <- mcmc %>%
  filter(name %in% sprintf("prob_class[%d,2]", 1:L)) %>%
  group_by(name) %>%
  summarise(p = mean(value), .groups = "drop") %>%
  mutate(l = as.integer(str_extract(name, "\\d+"))) %>%
  arrange(l) %>%
  pull(p)

## 選手ごとの確率を年俸と並べて見る
dat.tmp %>%
  mutate(p_high = round(p_high, 3)) %>%
  print(n = Inf)

## 年俸で並べてちょうど中央(26番目)にあたる選手
med_idx <- which(rank(dat.tmp$salary, ties.method = "first") == ceiling(L / 2))
dat.tmp[med_idx, ]

ans3 <- c(
  n_high = sum(p_high > 0.5),
  p_median_player = p_high[med_idx]
)
ans3

## 中央の選手の確率がどのような値になったかを見て，混合分布モデルが個人を
## どう扱っているのか(ハードな分類かソフトな分類か)を考えて，
## コメントとしてここに書いておくこと(採点はしません)
