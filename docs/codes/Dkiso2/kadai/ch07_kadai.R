# 心理学データ解析応用2 第7回 課題(配布コード) -----------------------------------
# 対応のある群の比較(テキスト第9講)
#
# このRコードは配布するものです。みなさんが書くのはStanコードのほうです。
# 1. このファイルを ch07_学籍番号_氏名.R という名前で保存し直す
# 2. Stanコードを書いて ch07_学籍番号_氏名.stan という名前で保存する
# 3. 下の stan_file の行を，自分のStanファイルの名前に書き換える
# 4. 新しいセッションで最初から最後まで実行し，エラーが出ないことを確かめる
# 5. .R と .stan の2つを提出する
#
# Stanコードの決まりごと(小問1)
# - data ブロックは N(人数)と，長さ2のベクトルがN個並んだ X を受け取る
# - 母数は2時点の平均 mu(長さ2のベクトル)，時点ごとの標準偏差 sd1，sd2，
#   時点間の相関 rho とする(テキストのコード9.1にならう)

# 準備 -------------------------------------------------------------------------
library(tidyverse)
library(cmdstanr)
## 補助関数集(MCMCtoDF・MCMCsummary・map_estimation)を同じフォルダに置いておく
source("00_Appendix2_functions.R")

## ここを自分のStanファイルの名前に書き換える
stan_file <- "ch07_学籍番号_氏名.stan"

# データ(テキストの表9.2) -------------------------------------------------------
dat_raw <- data.frame(
  ID = 1:4,
  period1 = c(10, 9, 4, 7),
  period2 = c(5, 4, 2, 3),
  period3 = c(9, 5, 3, 5)
)
## 1期と2期を使う。1行が1人，2列が2つの時点
X <- dat_raw %>%
  dplyr::select(period1, period2) %>%
  as.matrix()
dataSet <- list(N = NROW(X), X = X)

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

## MCMCサンプルを整然データにし，2時点の平均の差 diff = mu[2] - mu[1] を作る
mcmc <- fit %>% MCMCtoDF()
diff <- mcmc %>%
  dplyr::filter(name %in% c("mu[1]", "mu[2]")) %>%
  tidyr::pivot_wider(names_from = name, values_from = value) %>%
  dplyr::mutate(name = "diff", value = `mu[2]` - `mu[1]`) %>%
  dplyr::select(chain, iter, name, value)

## 90%確信区間で要約する
result <- mcmc %>%
  dplyr::filter(name %in% c("mu[1]", "mu[2]", "sd1", "sd2", "rho")) %>%
  dplyr::bind_rows(diff) %>%
  MCMCsummary(prob = 0.90)
result

get_value <- function(param, column) {
  return(as.numeric(result[[column]][result$name == param]))
}
ans2 <- c(
  diff_eap = get_value("diff", "EAP"),
  diff_map = get_value("diff", "MAP"),
  diff_lower = get_value("diff", "L90"),
  diff_upper = get_value("diff", "U90"),
  rho_eap = get_value("rho", "EAP"),
  rho_lower = get_value("rho", "L90"),
  rho_upper = get_value("rho", "U90")
)
ans2

# 小問3：差が0より大きい確率 ------------------------------------------------------
ans3 <- c(p_diff_over0 = mean(diff$value > 0))
ans3

## この確率から，1期から2期にかけて値が変化したといえるかどうかを考えて，
## コメントとしてここに書いておくこと(採点はしません)
