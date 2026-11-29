#@ after 8.6
## MCMCの結果8.1 三群の平均値の比較
## コード8.5(群の数を一般化したコード)を BetweenAnova.stan という名前で保存しておく
## MCMCは乱数なので，数値はテキストと少しずれる
modelA <- cmdstanr::cmdstan_model("BetweenAnova.stan")
fit <- modelA$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000
)
fit %>%
  MCMCtoDF() %>%
  MCMCsummary()
