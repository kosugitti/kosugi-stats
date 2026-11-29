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


# コード15.1 体重データの読み込みと描画 ------------------------------------

dat <- read_csv("Weight.csv")
# 図15.1 全期間のデータ
dat %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_breaks = "6 month")

# 図15.2 2019年から2020年のデータ
dat1 <- dat %>%
  dplyr::filter(date > "2019/01/01") %>%
  dplyr::filter(date < "2021/01/01")
dat1 %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_breaks = "2 month")

# コード15.3 混合分布モデルのコード --------------------------------------

model <- cmdstanr::cmdstan_model("changePoint1.stan")
dataSet <- list(L = NROW(dat1), W = dat1$weight)
fit <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  seed = 12345)

# コード15.4 混合分布モデルの結果を描く ------------------------------------

est1 <- fit %>%
  MCMCtoDF() %>%
  MCMCsummary() %>%
  mutate(EAP = as.numeric(EAP))
# 2つのモードの平均値(mu[1]が軽いほう，mu[2]が重いほう)
mu <- est1 %>%
  dplyr::filter(str_detect(name, "mu")) %>%
  pull(EAP)
# 各時点のtheta(軽いモードである確率)を時点の順に並べる
theta <- est1 %>%
  dplyr::filter(str_detect(name, "theta")) %>%
  mutate(time = str_extract(name, "\\d+") %>% as.numeric()) %>%
  arrange(time)

dat1 %>%
  mutate(date = as.Date(date),
         FLG = if_else(theta$EAP > 0.5, 1, 0)) %>%
  ggplot(aes(x = date, y = weight, color = as.factor(FLG))) +
  geom_point() +
  scale_x_date(date_breaks = "2 month") +
  geom_hline(yintercept = mu[1], color = 1) +
  geom_hline(yintercept = mu[2], color = 2) +
  theme(legend.position = "none")

# コード15.5 2021年のデータを取り出す -----------------------------------

dat2 <- dat %>%
  dplyr::filter(date > "2021/01/01") %>%
  dplyr::filter(date < "2021/11/01")
dat2 %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_breaks = "2 month")

# コード15.7 変化点検出モデルの推定 --------------------------------------

model2 <- cmdstanr::cmdstan_model("changePoint2.stan")
dataSet2 <- list(L = NROW(dat2), W = dat2$weight)
fit2 <- model2$sample(
  data = dataSet2,
  chains = 4,
  parallel_chains = 4,
  seed = 12345)
fit2 %>%
  MCMCtoDF() %>%
  MCMCsummary()

## ---- テキストの出力と図(サイトで追記) ----
## 出力15.1 いつでしょう(145は変化点 tau の EAP を丸めた行番号)
dat2[145, ]

# コード15.8 変化点と平均値を描く ---------------------------------------

Est2 <- fit2 %>%
  MCMCtoDF() %>%
  group_by(name) %>%
  summarise(MAP = map_estimation(value)) %>%
  pivot_wider(names_from = name, values_from = MAP) %>%
  rename(mu1 = "mu[1]", mu2 = "mu[2]")

dat2 %>%
  rowid_to_column("Date") %>%
  ggplot(aes(x = Date, y = weight)) +
  geom_point() +
  annotate("segment", x = 1, xend = Est2$tau,
           y = Est2$mu2, yend = Est2$mu2, color = 2) +
  annotate("segment", x = Est2$tau, xend = NROW(dat2),
           y = Est2$mu1, yend = Est2$mu1, color = 2) +
  geom_vline(xintercept = Est2$tau, color = 3, linewidth = 2)

# コード15.9 2016年のデータを取り出す -----------------------------------

dat3 <- dat %>%
  dplyr::filter(date > "2016/01/01") %>%
  dplyr::filter(date < "2016/12/10") %>%
  rowid_to_column("cDate")
dat3 %>%
  mutate(date = as.Date(date)) %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point() +
  scale_x_date(date_labels = "%m/%d")

## ---- テキストの出力と図(サイトで追記) ----
## 変化点を置く範囲の両端(100行目と250行目)の日付
dat3[c(100, 250), ]

# コード15.11 折線回帰モデルの推定 --------------------------------------

model3 <- cmdstanr::cmdstan_model("changePoint3.stan")
dataSet3 <- list(L = NROW(dat3), X = dat3$cDate, W = dat3$weight)
fit3 <- model3$sample(
  data = dataSet3,
  chains = 4,
  parallel_chains = 4,
  seed = 8931)
fit3 %>%
  MCMCtoDF() %>%
  MCMCsummary()

## ---- テキストの出力と図(サイトで追記) ----
## 変化点 tau の EAP(187行目)と95%区間の両端(181行目・189行目)の日付
dat3[c(181, 187, 189), ]

# コード15.12 折線回帰の結果を描く --------------------------------------

Est3 <- fit3 %>%
  MCMCtoDF() %>%
  group_by(name) %>%
  summarise(MAP = map_estimation(value)) %>%
  pivot_wider(names_from = name, values_from = MAP) %>%
  rename(beta0a = "beta0[1]", beta0b = "beta0[2]")

ggplot() +
  geom_point(data = dat3, aes(x = cDate, y = weight)) +
  stat_function(fun = function(x) Est3$beta0a + Est3$beta1a * x,
                color = 2, linetype = 2, linewidth = 2) +
  stat_function(fun = function(x) Est3$beta0b + Est3$beta1b * x,
                color = 2, linetype = 2, linewidth = 2) +
  geom_vline(xintercept = Est3$tau, color = 3, linewidth = 2)

# コード15.14 変化点を合わせた折線回帰の推定と描画 ------------------------------

model3b <- cmdstanr::cmdstan_model("changePoint3b.stan")
fit3b <- model3b$sample(
  data = dataSet3,
  chains = 4,
  parallel_chains = 4,
  seed = 8931)
Est3b <- fit3b %>%
  MCMCtoDF() %>%
  group_by(name) %>%
  summarise(MAP = map_estimation(value)) %>%
  pivot_wider(names_from = name, values_from = MAP)

ggplot() +
  geom_point(data = dat3, aes(x = cDate, y = weight)) +
  stat_function(fun = function(x) Est3b$beta0a + Est3b$beta1a * x,
                xlim = c(1, Est3b$tau),
                color = 2, linetype = 2, linewidth = 2) +
  stat_function(fun = function(x) Est3b$beta0b + Est3b$beta1b * x,
                xlim = c(Est3b$tau, NROW(dat3)),
                color = 2, linetype = 2, linewidth = 2) +
  geom_vline(xintercept = Est3b$tau, color = 3, linewidth = 2)

## ---- テキストの出力と図(サイトで追記) ----
## 変化点を合わせたモデルの MAP 推定値と，変化点 tau(169行目)の日付
Est3b
dat3[169, ]
