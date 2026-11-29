# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「階層線形モデル」の掲載コード(コード番号はテキストと同じ)
## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する
## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく

# 準備 ----------------------------------------------------------------------

rm(list = ls())
library(tidyverse)
library(cmdstanr)
source("00_Appendix2_functions.R")


# コード12.2 ポアソン回帰のコード ---------------------------------------

baseball <- read_csv("BaseballDecade.csv")

dat <- baseball %>%
  filter(position == "投手") %>%
  filter(team == "Swallows") %>%
  group_by(Name) %>%
  nest() %>%
  mutate(
    n = purrr::map_dbl(data, ~ NROW(.)),
    FLG = purrr::map_lgl(data, ~ anyNA(.$Win))
  ) %>%
  filter(n > 7) %>%
  filter(!FLG) %>%
  unnest(data) %>%
  select(Year, Name, salary, Win)

  dat.tmp <- dat %>%
  mutate(salary = salary / 1000) %>%
  mutate(ID = as.factor(Name)) %>%
  mutate(ID = as.numeric(ID))

dataSet <- list(
  L = NROW(dat.tmp),
  N = max(dat.tmp$ID),
  X = dat.tmp$salary,
  Y = dat.tmp$Win,
  index = dat.tmp$ID
)

model_pois <- cmdstanr::cmdstan_model("glm_poisson.stan")
fit <- model_pois$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 3000
)

# コード12.4 階層ポアソン回帰のコード -------------------------------------

dat_hr <- baseball %>%
  filter(Year == "2020年度") %>%
  filter(position != "投手") %>%
  filter(salary > 1000) %>%
  mutate(salary = salary / 1000) %>%
  select(Name, team, salary, HR) %>%
  na.omit() %>%
  mutate(teamID = as.numeric(as.factor(team)))

dataSet <- list(
  L = NROW(dat_hr),
  G = max(dat_hr$teamID),
  Gindex = dat_hr$teamID,
  X = dat_hr$salary,
  Y = dat_hr$HR
)

model_hlm <- cmdstanr::cmdstan_model("hlm_poisson.stan")
fit <- model_hlm$sample(
  data = dataSet,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 5000,
  seed = 1
)

fit %>%
  MCMCtoDF() %>%
  filter(name %in% c("gamma0", "gamma1", "tau0", "tau1")) %>%
  MCMCsummary(prob = 0.95)
