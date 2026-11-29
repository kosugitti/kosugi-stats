# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「確率的プログラミング；変化点と折線回帰」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード15.2 混合分布モデルのコード --------------------------------------

dat <- read_csv("Weight.csv")
dat1 <- dat %>%
  dplyr::filter(date > "2019/01/01") %>%
  dplyr::filter(date < "2021/01/01")

model <- cmdstanr::cmdstan_model("changePoint1.stan")
dataSet <- list(L = NROW(dat1), W = dat1$weight)
fit <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  seed = 12345)

## ---- テキストの出力と図(サイトで追記) ----
## 推定結果の要約(2つのモードの平均 mu と誤差のSD sigma)
est1 <- fit %>%
  MCMCtoDF() %>%
  MCMCsummary()
est1 %>%
  filter(name %in% c("mu[1]", "mu[2]", "sigma"))

## 図15.1 体重の時系列的推移(全期間)
dat %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_breaks = "6 month")

## 図15.2 2019-2020年のデータ
dat1 %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_breaks = "2 month")

## 図15.3 2つの体重のモード
## theta[l] の EAP が0.5を超える日は軽いモード(mu[1])，そうでない日は重いモード(mu[2])とみる
## 点の色は重いモードが赤，軽いモードが水色。横線は2つのモードの平均(黒が mu[1]，赤が mu[2])
e1 <- est1 %>%
  select(name, EAP) %>%
  mutate(EAP = as.numeric(EAP)) %>%
  deframe()
dat1 %>%
  mutate(date = as.Date(date),
         theta = e1[paste0("theta[", 1:n(), "]")],
         mode = if_else(theta > 0.5, "軽いモード", "重いモード"),
         mode = factor(mode, levels = c("重いモード", "軽いモード"))) %>%
  ggplot(aes(x = date, y = weight, color = mode)) +
  geom_point() +
  geom_hline(yintercept = e1["mu[1]"], color = "black") +
  geom_hline(yintercept = e1["mu[2]"], color = "red") +
  scale_x_date(date_breaks = "2 month")

## 図15.4 大きく変化したデータ(2021年1月から11月)
dat2 <- dat %>%
  filter(date > "2021/01/01") %>%
  filter(date < "2021/11/01")
dat2 %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_breaks = "2 month")

## MCMCの結果15.1 変化点検出モデルの推定結果
## テキストのコード15.3を changePoint2.stan という名前で保存しておく
model2 <- cmdstan_model("changePoint2.stan")
dataSet2 <- list(L = NROW(dat2), W = dat2$weight)
fit2 <- model2$sample(
  data = dataSet2,
  chains = 4,
  parallel_chains = 4,
  seed = 12345)
## tau のところで尤度が階段状に変わるので，treedepth の警告が出ることがある(結果はほぼ同じになる)
## mu は ordered 型なので，mu[1] が小さいほう(変化点より後)，mu[2] が大きいほう(変化点より前)の平均
est2 <- fit2 %>%
  MCMCtoDF() %>%
  MCMCsummary()
est2

## 出力15.1 いつでしょう(145は変化点 tau の EAP を丸めた行番号)
dat2[145, ]

## 図15.6 検出された変化点と平均値の違い(赤い線が前後の平均，緑の線が変化点)
e2 <- est2 %>%
  select(name, EAP) %>%
  mutate(EAP = as.numeric(EAP)) %>%
  deframe()
dat2 %>%
  rowid_to_column("Date") %>%
  ggplot(aes(x = Date, y = weight)) +
  geom_point() +
  annotate("segment", x = 1, xend = e2["tau"], y = e2["mu[2]"], yend = e2["mu[2]"], color = "red") +
  annotate("segment", x = e2["tau"], xend = NROW(dat2), y = e2["mu[1]"], yend = e2["mu[1]"], color = "red") +
  geom_vline(xintercept = e2["tau"], color = "green3", linewidth = 2)

## 図15.7 2016年の変化
dat3 <- dat %>%
  filter(date > "2016/01/01") %>%
  filter(date < "2016/12/10") %>%
  rowid_to_column("cDate")
dat3 %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_labels = "%m/%d")

## MCMCの結果15.2 折線回帰モデルの推定結果
## テキストのコード15.4を changePoint3.stan という名前で保存しておく(X にはデータの行番号 cDate を渡す)
model3 <- cmdstan_model("changePoint3.stan")
dataSet3 <- list(L = NROW(dat3), X = dat3$cDate, W = dat3$weight)
fit3 <- model3$sample(
  data = dataSet3,
  chains = 4,
  parallel_chains = 4,
  seed = 8931)
est3 <- fit3 %>%
  MCMCtoDF() %>%
  MCMCsummary()
est3

## 図15.9 折線回帰モデル推定結果(赤い破線が前半と後半の回帰直線，緑の線が変化点)
e3 <- est3 %>%
  select(name, EAP) %>%
  mutate(EAP = as.numeric(EAP)) %>%
  deframe()
## 2本の直線はデータの全期間にわたって引く(変化点と折れたところがずれているのが見える)
dat3 %>%
  mutate(lineA = e3["beta0[1]"] + e3["beta1a"] * cDate,
         lineB = e3["beta0[2]"] + e3["beta1b"] * cDate) %>%
  ggplot(aes(x = cDate, y = weight)) +
  geom_point() +
  geom_line(aes(y = lineA), color = "red", linetype = "dashed", linewidth = 2) +
  geom_line(aes(y = lineB), color = "red", linetype = "dashed", linewidth = 2) +
  geom_vline(xintercept = e3["tau"], color = "green3", linewidth = 2)

## 図15.10 変化点を合わせた折線回帰モデル
## テキストのコード15.5を changePoint3b.stan という名前で保存しておく
## (前略・後略の部分はコード15.4と同じ。model ブロックの beta0[1]，beta0[2] を beta0a，beta0b に書き換え，
##  beta0b は transformed parameters で計算するので事前分布は beta0a にだけ置く)
model3b <- cmdstan_model("changePoint3b.stan")
fit3b <- model3b$sample(
  data = dataSet3,
  chains = 4,
  parallel_chains = 4,
  seed = 8931)
est3b <- fit3b %>%
  MCMCtoDF() %>%
  MCMCsummary()
est3b
e3b <- est3b %>%
  select(name, EAP) %>%
  mutate(EAP = as.numeric(EAP)) %>%
  deframe()
dat3 %>%
  mutate(pred = if_else(cDate < e3b["tau"],
                        e3b["beta0a"] + e3b["beta1a"] * cDate,
                        e3b["beta0b"] + e3b["beta1b"] * cDate)) %>%
  ggplot(aes(x = cDate, y = weight)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red", linetype = "dashed", linewidth = 2) +
  geom_vline(xintercept = e3b["tau"], color = "green3", linewidth = 2)
