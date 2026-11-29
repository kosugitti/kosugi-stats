# 心理学データ解析応用2 第10回 課題(配布コード) -----------------------------------
# 階層線形モデル(テキスト第12講)
#
# このRコードは配布するものです。みなさんが書くのはStanコードのほうです。
# 1. このファイルを ch10_学籍番号_氏名.R という名前で保存し直す
# 2. Stanコードを書いて ch10_学籍番号_氏名.stan という名前で保存する
# 3. 下の stan_file の行を，自分のStanファイルの名前に書き換える
# 4. 新しいセッションで最初から最後まで実行し，エラーが出ないことを確かめる
# 5. .R と .stan の2つを提出する
#
# Stanコードの決まりごと(小問1)
# - data ブロックは L(データの行数＝投手の人数)，G(球団の数)，
#   長さLの整数の配列 Gindex(その投手が属する球団の番号)，
#   長さLの実数の配列 X(年俸・千万円単位)，長さLの整数の配列 Y(勝利数)を受け取る
# - 母数は球団ごとの切片 beta0 と傾き beta1(どちらも長さGの配列)，
#   その上位にある全体の切片 gamma0 と傾き gamma1，
#   球団間のばらつき tau0，tau1(どちらも0以上)の6つ
# - 勝利数はポアソン分布に従い，その平均を対数リンクで
#   beta0[Gindex[l]] + beta1[Gindex[l]] * X[l] から作る
# - beta0 は平均 gamma0・標準偏差 tau0 の正規分布，beta1 は平均 gamma1・標準偏差 tau1 の
#   正規分布に従う(授業の階層ポアソン回帰 hlm_poisson.stan にならう)

# 準備 -------------------------------------------------------------------------
library(tidyverse)
library(cmdstanr)
## 補助関数集(MCMCtoDF・MCMCsummary・map_estimation)を同じフォルダに置いておく
source("00_Appendix2_functions.R")

## ここを自分のStanファイルの名前に書き換える
stan_file <- "ch10_学籍番号_氏名.stan"

# データ ---------------------------------------------------------------------
## BaseballDecade.csv を同じフォルダに置いておく
baseball <- read_csv("BaseballDecade.csv") %>%
  filter(Year == "2020年度")

## 投手だけにし，年俸が1000万円を超える選手に絞る。年俸は千万円単位にする
pitcher <- baseball %>%
  filter(position == "投手") %>%
  filter(salary > 1000) %>%
  mutate(salary = salary / 1000) %>%
  select(Name, team, salary, Win) %>%
  na.omit()

## 球団名を as.factor の順(アルファベット順)に 1〜12 の番号にする
dat.tmp <- pitcher %>%
  mutate(teamID = as.numeric(as.factor(team)))

## 球団の番号と名前の対応(小問3で使う)
teams <- levels(as.factor(pitcher$team))
teams

dataSet <- list(
  L = nrow(dat.tmp),
  G = max(dat.tmp$teamID),
  Gindex = dat.tmp$teamID,
  X = dat.tmp$salary,
  Y = dat.tmp$Win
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
  filter(name %in% c("gamma0", "gamma1", "tau0", "tau1")) %>%
  MCMCsummary(prob = 0.90)
result

get_value <- function(param, column) {
  return(as.numeric(result[[column]][result$name == param]))
}
ans2 <- c(
  gamma0_eap = get_value("gamma0", "EAP"),
  gamma0_lower = get_value("gamma0", "L90"),
  gamma0_upper = get_value("gamma0", "U90"),
  gamma1_eap = get_value("gamma1", "EAP"),
  gamma1_lower = get_value("gamma1", "L90"),
  gamma1_upper = get_value("gamma1", "U90"),
  tau0_eap = get_value("tau0", "EAP")
)
ans2

# 小問3：切片が最大になる球団 ------------------------------------------------------
## 1回のサンプルごとに12球団の beta0 を横に並べる(1行が1回のサンプル)
G <- dataSet$G
b0 <- mcmc %>%
  filter(name %in% sprintf("beta0[%d]", 1:G)) %>%
  pivot_wider(names_from = name, values_from = value) %>%
  select(all_of(sprintf("beta0[%d]", 1:G)))

## 各サンプルで切片が最大になった球団の番号
best <- apply(as.matrix(b0), 1, which.max)

## 球団ごとに「その球団が最大になった割合」
p_tab <- sapply(1:G, function(g) mean(best == g))
names(p_tab) <- teams
round(p_tab, 3)

ans3 <- c(
  which_best = unname(which.max(p_tab)),
  p_best = max(p_tab)
)
ans3

## 得られた割合の大きさと，小問2の tau0 の値から，球団による違いをどの程度
## はっきり言えるかを考えて，コメントとしてここに書いておくこと(採点はしません)
