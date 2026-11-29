# 心理学データ解析応用2 第8回 課題(配布コード) -----------------------------------
# カテゴリカル分布をつかって(テキスト第10講)
#
# このRコードは配布するものです。みなさんが書くのはStanコードのほうです。
# 1. このファイルを ch08_学籍番号_氏名.R という名前で保存し直す
# 2. Stanコードを書いて ch08_学籍番号_氏名.stan という名前で保存する
# 3. 下の stan_file の行を，自分のStanファイルの名前に書き換える
# 4. 新しいセッションで最初から最後まで実行し，エラーが出ないことを確かめる
# 5. .R と .stan の2つを提出する
#
# Stanコードの決まりごと(小問1)
# - data ブロックは K(味の数)と，長さKの整数の配列 X(各味の票数)を受け取る
# - 母数は各味が選ばれる確率で，長さKの simplex である pi とする
#   (授業の携帯キャリアの例 categorical1.stan にならう)

# 準備 -------------------------------------------------------------------------
library(tidyverse)
library(cmdstanr)
## 補助関数集(MCMCtoDF・MCMCsummary・map_estimation)を同じフォルダに置いておく
source("00_Appendix2_functions.R")

## ここを自分のStanファイルの名前に書き換える
stan_file <- "ch08_学籍番号_氏名.stan"

# データ(テキストの課題文) -------------------------------------------------------
## 味の順は コーンポタージュ・チーズ・めんたい・野菜サラダ・たこ焼き
votes <- c(corn = 105, cheese = 80, mentai = 75, salad = 60, takoyaki = 45)
dataSet <- list(K = length(votes), X = unname(votes))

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
  dplyr::filter(stringr::str_detect(name, "^pi\\[")) %>%
  MCMCsummary(prob = 0.90)
result

get_value <- function(param, column) {
  return(as.numeric(result[[column]][result$name == param]))
}
ans2 <- c(
  pi1_eap = get_value("pi[1]", "EAP"),
  pi2_eap = get_value("pi[2]", "EAP"),
  pi3_eap = get_value("pi[3]", "EAP"),
  pi4_eap = get_value("pi[4]", "EAP"),
  pi5_eap = get_value("pi[5]", "EAP"),
  pi1_lower = get_value("pi[1]", "L90"),
  pi2_lower = get_value("pi[2]", "L90"),
  pi3_lower = get_value("pi[3]", "L90"),
  pi4_lower = get_value("pi[4]", "L90"),
  pi5_lower = get_value("pi[5]", "L90"),
  pi1_upper = get_value("pi[1]", "U90"),
  pi2_upper = get_value("pi[2]", "U90"),
  pi3_upper = get_value("pi[3]", "U90"),
  pi4_upper = get_value("pi[4]", "U90"),
  pi5_upper = get_value("pi[5]", "U90")
)
ans2

# 小問3：仮説が正しい確率 ---------------------------------------------------------
## 1回のサンプルごとに5つの確率を横に並べる(1行が1回のサンプル)
w <- mcmc %>%
  dplyr::filter(stringr::str_detect(name, "^pi\\[")) %>%
  tidyr::pivot_wider(names_from = name, values_from = value)

ans3 <- c(
  ## コーンポタージュ味がチーズ味より好まれている確率
  p_corn_over_cheese = mean(w$`pi[1]` > w$`pi[2]`),
  ## コーンポタージュ味が他のどの味よりも好まれている確率(連言命題)
  p_corn_best = mean(w$`pi[1]` > w$`pi[2]` &
                     w$`pi[1]` > w$`pi[3]` &
                     w$`pi[1]` > w$`pi[4]` &
                     w$`pi[1]` > w$`pi[5]`)
)
ans3

## この2つの確率から，それぞれの仮説が言えるかどうかを考えて，
## コメントとしてここに書いておくこと(採点はしません)
