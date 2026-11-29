# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「混合分布モデル」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード13.4 混合分布モデルのコード --------------------------------------

dat <- read_csv("BaseballDecade.csv")
dat.tmp <- dat %>%
  filter(position != "投手") %>%
  filter(Games > 50) %>%
  filter(team == "Tigers") %>%
  mutate(salary.log = log(salary)) %>%
  dplyr::select(salary.log, Name) %>%
  rowid_to_column("ID")

dataSet <- list(K = 2, L = NROW(dat.tmp), Y = dat.tmp$salary.log)
model <- cmdstanr::cmdstan_model("latent.stan")
fit <- model$sample(data = dataSet, chains = 4, parallel_chains = 4)

## ---- テキストの出力と図(サイトで追記) ----
## 図13.1 Tigersの選手年俸(対数)の分布(赤い線は密度のカーブ)
dat.tmp %>%
  ggplot(aes(x = salary.log)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15) +
  geom_density(color = "red")

## 図13.2 Tigersの選手を年俸で階層的クラスタリング(ウォード法による)
## dendextend パッケージ(install.packages("dendextend") で入れておく)で2つのクラスターに色を付け，
## 樹形図の線分を ggplot で描いた
dend <- dat.tmp %>%
  dplyr::select(salary.log) %>%
  dist() %>%
  hclust(method = "ward.D2") %>%
  as.dendrogram() %>%
  dendextend::set("branches_k_color", k = 2) %>%
  dendextend::as.ggdend()
ggplot() +
  geom_segment(
    data = dend$segments,
    aes(x = x, y = y, xend = xend, yend = yend, col = col), linewidth = 1
  ) +
  theme(legend.position = "none")

## MCMCの結果13.1 混合正規モデルの推定結果(平均と標準偏差だけを表示)
mcmc <- fit %>% MCMCtoDF()
mcmc %>%
  filter(str_detect(name, "^mu|^sigma")) %>%
  MCMCsummary()

## 図13.5 選手のクラスタリング
## 年俸の高い方の分布(2番目)に入る確率 prob_class[l,2] の EAP が0.5を超えた選手を「超一流」とした
cls <- mcmc %>%
  filter(str_detect(name, "^prob_class\\[\\d+,2\\]")) %>%
  group_by(name) %>%
  summarise(p2 = mean(value)) %>%
  mutate(ID = str_extract(name, "\\d+") %>% as.numeric()) %>%
  mutate(Class = if_else(p2 > 0.5, "超一流", "一般"))
dat.tmp %>%
  left_join(cls, by = "ID") %>%
  ggplot(aes(x = exp(salary.log), fill = Class)) +
  geom_histogram(bins = 70)

# コード13.6 ゼロ過剰ポアソンモデルのコード ----------------------------------

dat.tmp <- dat %>%
  dplyr::filter(position == "投手") %>%
  dplyr::filter(Games > 50) %>%
  dplyr::select(Save)

model <- cmdstan_model("ziPoisson.stan")
dataSet <- list(L = NROW(dat.tmp), Y = dat.tmp$Save)
fit <- model$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4
)

## ---- テキストの出力と図(サイトで追記) ----
## 図13.6 投手のセーブ数
dat.tmp %>%
  ggplot(aes(x = Save)) +
  geom_histogram(bins = 30)

## 図13.7 さまざまなポアソン分布(lambda は1.5，3，4.5，10.5)
expand_grid(lambda = c(1.5, 3, 4.5, 10.5), Seed = 0:20) %>%
  mutate(Probability = dpois(Seed, lambda)) %>%
  ggplot(aes(x = Seed, y = Probability, color = as.factor(lambda))) +
  geom_line() +
  geom_point(color = "black") +
  theme(legend.position = "none")

## MCMCの結果13.2 ゼロ過剰ポアソン分布の推定結果
est <- fit %>%
  MCMCtoDF() %>%
  MCMCsummary()
est

## 図13.9 ゼロ過剰ポアソン分布による当てはめ。上がロウデータ，下が事後予測分布
## EAP 推定値の theta と lambda を使い，投手の人数ぶんの予測データを作った
theta <- est %>% filter(name == "theta") %>% pull(EAP) %>% as.numeric()
lambda <- est %>% filter(name == "lambda") %>% pull(EAP) %>% as.numeric()
set.seed(12345)
L <- NROW(dat.tmp)
pred <- tibble(Save = rbinom(L, 1, theta) * rpois(L, lambda))
bind_rows(
  dat.tmp %>% mutate(type = "1.データ"),
  pred %>% mutate(type = "2.事後予測")
) %>%
  ggplot(aes(x = Save)) +
  geom_histogram(binwidth = 1) +
  facet_wrap(~type, ncol = 1, scales = "free")
