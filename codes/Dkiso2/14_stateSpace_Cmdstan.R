# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「確率的プログラミング；状態空間モデル」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード16.2 状態空間モデルのコード --------------------------------------

dat <- read_csv("Weight.csv")
dat1 <- dat %>%
  filter(date > "2020/01/01") %>%
  mutate(date = as.Date(date))

model <- cmdstan_model("StateSpace.stan")
dataSet <- list(L = NROW(dat1), W = dat1$weight)
fit1 <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4
)

fit1.df <- fit1$draws() %>%
  posterior::as_draws_df() %>%
  as_tibble() %>%
  select(-.chain, -.iteration, -.draw) %>%
  rowid_to_column("iter") %>%
  pivot_longer(-iter, names_to = "Varname") %>%
  group_by(Varname) %>%
  summarise(
    EAP = mean(value),
    MED = median(value),
    MAP = map_estimation(value),
    SD = sd(value),
    L95 = quantile(value, probs = 0.025),
    L50 = quantile(value, probs = 0.25),
    U50 = quantile(value, probs = 0.75),
    U95 = quantile(value, probs = 0.975)
  )

Est1 <- fit1.df %>%
  dplyr::filter(str_detect(Varname, "mu")) %>%
  dplyr::mutate(ID = str_extract(Varname, pattern = "\\d+") %>%
  as.numeric()) %>%
  arrange(ID)

g <- dat1 %>%
  rowid_to_column("ID") %>%
  left_join(Est1, by = "ID") %>%
  ggplot(aes(x = ID, y = weight, ymin = L95, ymax = U95)) +
  geom_point() +
  geom_point(aes(x = ID, y = MAP), color = palette()[2]) +
  geom_ribbon(fill = palette()[3], alpha = 0.2)
plot(g)

## ---- テキストの出力と図(サイトで追記) ----
## 推定結果の要約(状態の初期値 muZero・観測誤差 sig・状態の変化の大きさ tau)
fit1.df %>%
  filter(Varname %in% c("muZero", "sig", "tau"))

## 図16.3 2020年以降の体重変化(テキストではコード16.2より前に出てくる図。2020年1月から2021年12月までのデータ)
dat1 %>%
  ggplot(aes(x = date, y = weight)) +
  geom_point()

# コード16.3 日付は連続かな? -----------------------------------------

dat1 %>%
  mutate(lag = lag(date)) %>%
  mutate(date = as.Date(date), lag = as.Date(lag)) %>%
  mutate(FLG = date - lag) %>%
  dplyr::filter(FLG > 1)

# コード16.4 連続したデータを作り欠測値に仮の値を代入する ---------------------------

fullDays <-
  data.frame(date = as.Date("2020/01/01"):as.Date("2021/12/01")) %>%
  mutate(date = as.Date(date, origin = "1970-01-01")) %>%
  left_join(dat1, by = "date") %>%
  tidyr::replace_na(list(weight = 999, bodyFat = 999))

## ---- テキストの出力と図(サイトで追記) ----
## 出力16.2 抜けている日を無くした完全データセット(先頭15行)
fullDays %>% head(15)

# コード16.6 Stanに与えるデータセット -----------------------------------

dataSet <- list(L = NROW(fullDays), W = fullDays$weight,
                Nmiss = sum(fullDays$weight == 999))

# コード16.7 欠測値補間モデルの推定 --------------------------------------

model2 <- cmdstan_model("StateSpace2.stan")
fit2 <- model2$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4
)

summaryFunction <- function(fit) {
  fit.df <- fit$draws() %>%
    posterior::as_draws_df() %>%
    as_tibble() %>%
    select(-.chain, -.iteration, -.draw) %>%
    rowid_to_column("iter") %>%
    pivot_longer(-iter, names_to = "Varname") %>%
    group_by(Varname) %>%
    summarise(
      MAP = map_estimation(value),
      L95 = quantile(value, probs = 0.025),
      U95 = quantile(value, probs = 0.975)
    )
  return(fit.df)
}
fit2.df <- summaryFunction(fit2)

# コード16.8 プロット用にデータを整形する関数とプロットのコード ------------------------

Est2 <- fit2.df %>%
  dplyr::filter(str_detect(Varname, "mu")) %>%
  dplyr::filter(!str_detect(Varname, "muZero")) %>%
  dplyr::mutate(ID = str_extract(Varname, pattern = "\\d+") %>%
  as.numeric()) %>%
  arrange(ID) %>%
  select(ID, MAP, U95, L95)

Est2miss <- fit2.df %>%
  dplyr::filter(str_detect(Varname, "Miss_W")) %>%
  dplyr::mutate(ID = str_extract(Varname, pattern = "\\d+") %>%
  as.numeric()) %>%
  arrange(ID) %>%
  select(ID, MAP, U95, L95)

### plot用の関数を準備
plotFunction <- function(fullDays, Est, MissEst) {
  tmp <- fullDays %>%
    rowid_to_column("ID") %>%
    left_join(Est, by = "ID") %>%
    rowwise() %>%
    mutate(FLG = if (weight != 999) {1} else {2})
  misJ <- 1
  tmp$weight2 <- NA
  tmp$weight2U <- NA
  tmp$weight2L <- NA
  for (i in 1:NROW(tmp)) {
    if (tmp$FLG[i] == 2) {
      tmp$weight2[i] <- MissEst$MAP[misJ]
      tmp$weight2U[i] <- MissEst$U95[misJ]
      tmp$weight2L[i] <- MissEst$L95[misJ]
      misJ <- misJ + 1
    } else {
      tmp$weight2[i] <- tmp$weight[i]
      tmp$weight2U[i] <- tmp$weight[i]
      tmp$weight2L[i] <- tmp$weight[i]
    }
  }
  return(tmp)
}

plot.tmp <- plotFunction(fullDays, Est2, Est2miss)
g <- ggplot(data = plot.tmp) +
  geom_point(aes(x = date, y = weight2)) +
  geom_errorbar(aes(x = date, y = weight2, ymin = weight2L,
                    ymax = weight2U, color = palette()[2])) +
  geom_point(aes(x = date, y = MAP, color = palette()[3])) +
  geom_errorbar(aes(x = date, y = MAP, ymin = L95,
                    ymax = U95, color = palette()[4])) +
  scale_x_date(date_breaks = "1 month",
                limits = as.Date(c("2020-01-01", "2020-05-01"))) +
  theme(legend.position = "none")
plot(g)

## ---- テキストの出力と図(サイトで追記) ----
## 図16.6 欠損していても推定できる(コード16.8の最後の plot(g) で描いた図)
## 黒点が実測値，緑点と赤いエラーバーが状態 mu の推定値，青いエラーバーが欠測の日の体重の推定値
## 本文で触れている2020年1月12日(欠測の日)の推定値
plot.tmp %>%
  filter(date == as.Date("2020-01-12")) %>%
  select(date, weight2, weight2L, weight2U)

# コード16.9 年末までデータを伸ばして推定する ---------------------------------

fullDays <-
  data.frame(date = as.Date("2020/01/01"):as.Date("2021/12/31")) %>%
  mutate(date = as.Date(date, origin = "1970-01-01")) %>%
  left_join(dat1, by = "date") %>%
  tidyr::replace_na(list(weight = 999))
dataSet <- list(L = NROW(fullDays), W = fullDays$weight,
                Nmiss = sum(fullDays$weight == 999))
fit3 <- model2$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4
)
fit3.df <- summaryFunction(fit3)
Est3 <- fit3.df %>%
  dplyr::filter(str_detect(Varname, "mu")) %>%
  dplyr::filter(!str_detect(Varname, "muZero")) %>%
  dplyr::mutate(ID = str_extract(Varname, pattern = "\\d+") %>%
  as.numeric()) %>%
  arrange(ID) %>%
  select(ID, MAP, U95, L95)
Est3miss <- fit3.df %>%
  dplyr::filter(str_detect(Varname, "Miss_W")) %>%
  dplyr::mutate(ID = str_extract(Varname, pattern = "\\d+") %>%
  as.numeric()) %>%
  arrange(ID) %>%
  select(ID, MAP, U95, L95)
plot.tmp <- plotFunction(fullDays, Est3, Est3miss)
g <- ggplot(data = plot.tmp) +
  geom_point(aes(x = date, y = weight2)) +
  geom_errorbar(aes(x = date, y = weight2, ymin = weight2L,
                    ymax = weight2U, color = palette()[2])) +
  geom_point(aes(x = date, y = MAP, color = palette()[3])) +
  geom_errorbar(aes(x = date, y = MAP, ymin = L95,
                    ymax = U95, color = palette()[4])) +
  scale_x_date(date_breaks = "1 month",
                limits = as.Date(c("2021-05-01", "2021-12-31"))) +
  theme(legend.position = "none")
plot(g)

# コード16.10 予想される2021年末の体重(一部略) -----------------------------

plot.tmp %>% tail
## # A tibble: 6 × 11
## # Rowwise:
##      ID date       weight bodyFat   MAP   U95   L95   FLG weight2 weight2U
##   <dbl> <date>      <dbl>   <dbl> <dbl> <dbl> <dbl> <dbl>   <dbl>    <dbl>
## 1   738 2021-12-26    999      NA  82.3  83.8  80.5     2    82.1     84.0
## 2   739 2021-12-27    999      NA  82.3  83.8  80.5     2    82.1     84.0
## 3   740 2021-12-28    999      NA  82.4  83.9  80.5     2    81.9     84.0
## 4   741 2021-12-29    999      NA  82.3  83.9  80.5     2    82.1     84.1
## 5   742 2021-12-30    999      NA  82.2  84.0  80.4     2    82.2     84.1
## 6   743 2021-12-31    999      NA  82.3  84.0  80.4     2    82.2     84.2
## # ℹ 1 more variable: weight2L <dbl>

# コード16.12 2階差分トレンドモデルの推定 ----------------------------------

model3 <- cmdstan_model("StateSpace3.stan")
fit4 <- model3$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_sampling = 5000
)
fit4.df <- summaryFunction(fit4)
Est4 <- fit4.df %>%
  dplyr::filter(str_detect(Varname, "mu")) %>%
  dplyr::filter(!str_detect(Varname, "muZero")) %>%
  dplyr::mutate(ID = str_extract(Varname, pattern = "\\d+") %>%
  as.numeric()) %>%
  arrange(ID) %>%
  select(ID, MAP, U95, L95)
Est4miss <- fit4.df %>%
  dplyr::filter(str_detect(Varname, "Miss_W")) %>%
  dplyr::mutate(ID = str_extract(Varname, pattern = "\\d+") %>%
  as.numeric()) %>%
  arrange(ID) %>%
  select(ID, MAP, U95, L95)
plot.tmp <- plotFunction(fullDays, Est4, Est4miss)
g <- ggplot(data = plot.tmp) +
  geom_point(aes(x = date, y = weight2)) +
  geom_errorbar(aes(x = date, y = weight2, ymin = weight2L,
                    ymax = weight2U, color = palette()[2])) +
  geom_point(aes(x = date, y = MAP, color = palette()[3])) +
  geom_errorbar(aes(x = date, y = MAP, ymin = L95,
                    ymax = U95, color = palette()[4])) +
  scale_x_date(date_breaks = "1 month",
                limits = as.Date(c("2021-05-01", "2021-12-31"))) +
  theme(legend.position = "none")
plot(g)

# コード16.13 2階差分トレンドで予想される2021年末の体重(一部略) --------------------

plot.tmp %>% tail()
## # A tibble: 6 × 11
## # Rowwise:
##      ID date       weight bodyFat   MAP   U95   L95   FLG weight2 weight2U
##   <dbl> <date>      <dbl>   <dbl> <dbl> <dbl> <dbl> <dbl>   <dbl>    <dbl>
## 1   738 2021-12-26    999      NA  83.4  85.7  82.0     2    83.5     85.8
## 2   739 2021-12-27    999      NA  83.5  85.9  81.9     2    83.8     86.0
## 3   740 2021-12-28    999      NA  83.6  86.0  81.9     2    83.6     86.1
## 4   741 2021-12-29    999      NA  83.6  86.2  81.9     2    83.8     86.3
## 5   742 2021-12-30    999      NA  83.7  86.4  81.9     2    84.0     86.5
## 6   743 2021-12-31    999      NA  83.7  86.5  81.8     2    83.9     86.7
## # ℹ 1 more variable: weight2L <dbl>
