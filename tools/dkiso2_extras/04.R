#@ after 6.4
## Rの出力6.2 Welchの補正の例(テキストではコンソールの写しだけを載せている)
t.test(groupA, groupB, var.equal = FALSE)

#@ after 6.7
## 本文の「1回目のサンプルは…，2回目のサンプルは…」は，1本目のチェインの最初の2つのMCMCサンプル
fit2$draws(c("mu1", "mu2"), format = "df") %>%
  as_tibble() %>%
  head(2)
