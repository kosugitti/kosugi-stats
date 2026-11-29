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

## ---- テキストの出力と図(サイトで追記) ----
## 出力12.1 選手ごとに畳み込んだデータ(コードの7行目まで)
baseball %>%
  filter(position == "投手") %>%
  filter(team == "Swallows") %>%
  group_by(Name) %>%
  nest()

## 推定結果の要約
fit
fit %>%
  MCMCtoDF() %>%
  MCMCsummary()

## 図12.1 一流選手の年俸と勝利数(図の下の表は年俸と勝ち星を年度ごとに並べたもの)
dat.tmp %>%
  ggplot(aes(x = salary, y = Win, color = Name)) +
  geom_point() +
  labs(title = "年俸と勝ち星の関係")
dat %>%
  select(Year, Name, salary) %>%
  pivot_wider(names_from = Year, values_from = salary)
dat %>%
  select(Year, Name, Win) %>%
  pivot_wider(names_from = Year, values_from = Win)

## 図12.4 ポアソン分布を使ったGLMMの結果
## 細い線は選手ごとの予測(個人差 mu を入れたもの)，太い破線は個人差を入れずに全員をまとめたポアソン回帰
est <- fit %>%
  MCMCtoDF() %>%
  MCMCsummary()
b0 <- est %>% filter(name == "beta0") %>% pull(EAP) %>% as.numeric()
b1 <- est %>% filter(name == "beta1") %>% pull(EAP) %>% as.numeric()
mu <- est %>% filter(str_detect(name, "^mu")) %>% pull(EAP) %>% as.numeric()
xs <- seq(min(dat.tmp$salary), max(dat.tmp$salary), length.out = 100)
lines.ind <- expand_grid(ID = seq_along(mu), x = xs) %>%
  mutate(lambda = exp(b0 + b1 * x + mu[ID]))
pool <- coef(glm(Win ~ salary, family = poisson, data = dat.tmp))
lines.all <- tibble(x = xs, lambda = exp(pool[1] + pool[2] * xs))
ggplot() +
  geom_point(data = dat.tmp, aes(x = salary, y = Win, color = Name)) +
  geom_line(data = lines.ind, aes(x = x, y = lambda, group = ID), color = "magenta") +
  geom_line(data = lines.all, aes(x = x, y = lambda), color = "red",
            linetype = "dashed", linewidth = 2) +
  theme(legend.position = "none")

## 図12.5 階層データの分析が必要な理由(作った例。3つの群は，群の中では右下がり)
set.seed(12345)
sim <- tibble(group = rep(c("Group A", "Group B", "Group C"), each = 100),
              cx = rep(c(20, 40, 70), each = 100),
              cy = rep(c(10, 40, 60), each = 100)) %>%
  mutate(X1 = cx + rnorm(n(), 0, 12),
         Y1 = cy - 0.6 * (X1 - cx) + rnorm(n(), 0, 8))
sim %>%
  ggplot(aes(x = X1, y = Y1)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)
sim %>%
  ggplot(aes(x = X1, y = Y1, color = group, shape = group)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)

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

## ---- テキストの出力と図(サイトで追記) ----
## 図12.6 球団ごとにバラバラにポアソン回帰をした結果
grid.team <- dat_hr %>%
  group_by(team, teamID) %>%
  summarise(lo = min(salary), hi = max(salary), .groups = "drop") %>%
  mutate(x = map2(lo, hi, ~ seq(.x, .y, length.out = 100))) %>%
  unnest(x)
sep <- dat_hr %>%
  group_by(team) %>%
  nest() %>%
  mutate(b = map(data, ~ coef(glm(HR ~ salary, family = poisson, data = .)))) %>%
  mutate(b0 = map_dbl(b, 1), b1 = map_dbl(b, 2)) %>%
  select(team, b0, b1)
curve.sep <- grid.team %>%
  left_join(sep, by = "team") %>%
  mutate(y = exp(b0 + b1 * x))
ggplot() +
  geom_point(data = dat_hr, aes(x = salary, y = HR, color = team)) +
  geom_line(data = curve.sep, aes(x = x, y = y, color = team), linewidth = 1.2)

## 図12.8 階層線形モデルの球団ごとの予測(実線は EAP，破線は50%確信区間)
draws <- fit$draws(c("beta0", "beta1"), format = "draws_matrix")
band <- grid.team %>%
  mutate(q = map2(teamID, x, function(g, xx) {
    lam <- exp(draws[, paste0("beta0[", g, "]")] + draws[, paste0("beta1[", g, "]")] * xx)
    return(tibble(eap = mean(lam), l25 = quantile(lam, 0.25), u75 = quantile(lam, 0.75)))
  })) %>%
  unnest(q)
ggplot() +
  geom_point(data = dat_hr, aes(x = salary, y = HR, color = team), show.legend = FALSE) +
  geom_line(data = band, aes(x = x, y = eap, color = team), linewidth = 1.2, show.legend = FALSE) +
  geom_line(data = band, aes(x = x, y = l25, color = team), linetype = "dashed", show.legend = FALSE) +
  geom_line(data = band, aes(x = x, y = u75, color = team), linetype = "dashed", show.legend = FALSE) +
  facet_wrap(~team, ncol = 3, scales = "free")
