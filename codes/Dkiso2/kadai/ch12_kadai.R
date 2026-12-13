# 心理学データ解析応用2 第12回 課題(配布コード) -----------------------------------
# 項目反応理論(テキスト第14講)
#
# このRコードは配布するものです。みなさんが書くのはStanコードのほうです。
# 1. このファイルを ch12_学籍番号_氏名.R という名前で保存し直す
# 2. Stanコードを書いて ch12_学籍番号_氏名.stan という名前で保存する
# 3. 下の stan_file の行を，自分のStanファイルの名前に書き換える
# 4. 新しいセッションで最初から最後まで実行し，エラーが出ないことを確かめる
# 5. .R と .stan の2つを提出する
#
# Stanコードの決まりごと(小問1)
# - 2パラメータロジスティックモデルを，整然データ(1行が「誰が・どの項目に・どう答えたか」)を
#   受け取る形で書く
# - data ブロックは L(データの行数)，N(被験者の数)，M(項目の数)，
#   長さLの整数の配列 Pid(被験者の番号)，Qid(項目の番号)，resp(反応＝0か1)を受け取る
# - 母数は，識別力 a(0以上・長さM)，困難度 b(長さM)，被験者母数 theta(長さN)の3つ
#   (授業の twoParameters.stan を，整然データ用に書き換える)

# 準備 -------------------------------------------------------------------------
library(tidyverse)
library(cmdstanr)
## 補助関数集(MCMCtoDF・MCMCsummary・map_estimation)を同じフォルダに置いておく
source("00_Appendix2_functions.R")

## ここを自分のStanファイルの名前に書き換える
stan_file <- "ch12_学籍番号_氏名.stan"

# データ ---------------------------------------------------------------------
## IRTsample.csv を同じフォルダに置いておく
## 配布データは500名ぶん。課題では先頭200名だけを使う(母数が増えすぎるため)
dat <- read_csv("IRTsample.csv")
dat <- head(dat, 200)

## 整然データにする(授業のコード14.6と同じ)
dat.tmp <- dat %>%
  rowid_to_column("Pid") %>%
  pivot_longer(-Pid) %>%
  mutate(Qid = str_extract(name, pattern = "\\d+") %>% as.numeric()) %>%
  dplyr::select(Pid, Qid, value)

## 授業と同じく，わざと欠測値を与えてから，欠測の行を落とす
dat.tmp$value[1] <- NA
dat.tmp$value[11:13] <- NA
dat.tmp <- na.omit(dat.tmp)
dat.tmp %>% head(20)

dataSet <- list(
  L = NROW(dat.tmp),
  N = max(dat.tmp$Pid),
  M = max(dat.tmp$Qid),
  Pid = dat.tmp$Pid,
  Qid = dat.tmp$Qid,
  resp = dat.tmp$value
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

## 被験者母数や通過率まで整然データにすると大きくなりすぎるので，
## 項目母数 a と b だけを取り出して要約する
mcmc <- fit$draws(variables = c("a", "b")) %>%
  posterior::as_draws_df() %>%
  as_tibble() %>%
  dplyr::rename(iter = .draw, chain = .chain) %>%
  dplyr::select(-.iteration) %>%
  pivot_longer(-c(chain, iter))
result <- mcmc %>% MCMCsummary()
result %>% print(n = Inf)

M <- dataSet$M
get_eap <- function(param) {
  return(as.numeric(result$EAP[result$name == param]))
}
a_eap <- sapply(sprintf("a[%d]", 1:M), get_eap)
b_eap <- sapply(sprintf("b[%d]", 1:M), get_eap)
ans2 <- c(
  setNames(a_eap, paste0("a", 1:M, "_eap")),
  setNames(b_eap, paste0("b", 1:M, "_eap"))
)
ans2

# 小問3：困難度の順位 --------------------------------------------------------------
## EAPで見て，最も困難度が高い項目と最も低い項目
hardest <- which.max(b_eap)
easiest <- which.min(b_eap)

## MCMCサンプルの1つ1つについて，10項目の困難度のうちどれが最大かを調べる
b_draws <- mcmc %>%
  filter(str_detect(name, "^b\\[")) %>%
  mutate(Qid = as.integer(str_extract(name, "\\d+"))) %>%
  group_by(chain, iter) %>%
  summarise(max_item = Qid[which.max(value)], .groups = "drop")
table(b_draws$max_item)

## EAPで最も困難度が高いとした項目が，実際に最大になった割合
p_hardest <- mean(b_draws$max_item == hardest)

ans3 <- c(
  hardest = hardest,
  easiest = easiest,
  p_hardest = p_hardest
)
ans3

## p_hardest の値を見て，項目の難しさに順位をつけてよいかどうかを考えて，
## コメントとしてここに書いておくこと(採点はしません)
