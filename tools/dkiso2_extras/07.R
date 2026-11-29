#@ after 9.3
## MCMCの結果9.1 対応ある二群の仮想データを推定した結果
## テキストのコード9.1(対応ある二群のデータ生成モデル)を paired.stan という名前で保存しておく
## 乱数で作ったデータなので，数値はテキストと少しずれる
model <- cmdstanr::cmdstan_model("paired.stan")
fit <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4
)
fit %>%
  MCMCtoDF() %>%
  MCMCsummary()

#@ after 9.4
## Rの出力9.1 対応ある二群の仮想データ・整然版(pivot_longer まで進めた段階＝cond 列を作る前)
## MASS パッケージの select と名前がぶつかるので dplyr::select と書く
tidy_data %>%
  dplyr::select(ID, name, value)
