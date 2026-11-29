#@ after 16.2
## 推定結果の要約(状態の初期値 muZero・観測誤差 sig・状態の変化の大きさ tau)
fit1.df %>%
  filter(Varname %in% c("muZero", "sig", "tau"))

## 図16.3 2020年の体重変化(テキストではコード16.2より前に出てくる図。2020年1月から2021年12月までのデータ)
dat1 %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point()

#@ after 16.4
## 出力16.2 抜けている日を無くした完全データセット(先頭15行)
fullDays %>% head(15)

#@ after 16.8
## 図16.6 欠損していても推定できる(コード16.8は図を g に入れるところまでなので，ここで描く)
## 黒点が実測値，緑点と赤いエラーバーが状態 mu の推定値，青いエラーバーが欠測の日の体重の推定値
plot(g)
## 本文で触れている2020年1月12日(欠測の日)の推定値
plot.tmp %>%
  filter(date == as.Date("2020-01-12")) %>%
  select(date, weight2, weight2L, weight2U)
