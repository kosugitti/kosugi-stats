#@ after 9.5
## Rの出力9.1 対応ある二群の仮想データ・整然版(pivot_longer まで進めた段階＝cond 列を作る前)
## MASS パッケージの select と名前がぶつかるので dplyr::select と書く
tidy_data %>%
  dplyr::select(ID, name, value)
