#@ after 11.2
## 図11.1 回帰線に伴う誤差分布
## 最尤法の回帰線(青)のいくつかの点に，誤差の正規分布(赤)を横向きに描き足したもの
result.lm <- lm(height ~ weight, data = dat)
b <- coef(result.lm)
s <- sigma(result.lm)
curves <- expand_grid(x0 = c(65, 75, 80, 83, 86, 89, 94, 107), z = seq(-4, 4, length.out = 100)) %>%
  mutate(
    weight = x0 + 3 * exp(-z^2 / 2),
    height = b[1] + b[2] * x0 + z * s
  )
dat %>%
  ggplot(aes(x = weight, y = height)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "dodgerblue", linewidth = 2) +
  geom_path(data = curves, aes(group = x0), color = "red", linewidth = 1)

## 図11.3 身長を体重で回帰するモデル
dat %>%
  ggplot(aes(x = weight, y = height)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)

## cmdstanrの出力11.1 ベイズ推定の結果
fit$print(c("beta0", "beta1", "sig"))

## Rの出力11.1 ML推定の結果
summary(result.lm)

#@ after 11.4
## 図11.5 離散変数が目的変数だとおかしなことになる(0/1のデータに直線を当てはめた)
dat2 %>%
  ggplot(aes(x = Games, y = Pitcher)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)

## 図11.6 ロジスティック関数
tibble(x = seq(-10, 10, length.out = 200)) %>%
  mutate(y = 1 / (1 + exp(-x))) %>%
  ggplot(aes(x = x, y = y)) +
  geom_line() +
  geom_hline(yintercept = c(0, 1), linetype = "dashed")

## 図11.8 ロジスティック回帰分析の結果
## 太線は beta0, beta1 の MAP 推定値で描いた回帰線，破線は試合数ごとの50%(濃い)と95%(薄い)確信区間
draws <- fit.logistic$draws(c("beta0", "beta1"), format = "df")
b0 <- map_estimation(draws$beta0)
b1 <- map_estimation(draws$beta1)
curve.logistic <- tibble(Games = seq(min(dat2$Games), max(dat2$Games), length.out = 100)) %>%
  mutate(
    MAP = 1 / (1 + exp(-(b0 + b1 * Games))),
    q = map(Games, function(x) {
      p <- 1 / (1 + exp(-(draws$beta0 + draws$beta1 * x)))
      return(tibble(L95 = quantile(p, 0.025), L50 = quantile(p, 0.25),
                    U50 = quantile(p, 0.75), U95 = quantile(p, 0.975)))
    })
  ) %>%
  unnest(q)
ggplot() +
  geom_point(data = dat2, aes(x = Games, y = Pitcher)) +
  geom_line(data = curve.logistic, aes(x = Games, y = MAP), color = "dodgerblue2", linewidth = 2) +
  geom_line(data = curve.logistic, aes(x = Games, y = L50), color = "dodgerblue3", linetype = "dashed") +
  geom_line(data = curve.logistic, aes(x = Games, y = U50), color = "dodgerblue3", linetype = "dashed") +
  geom_line(data = curve.logistic, aes(x = Games, y = L95), color = "skyblue3", linetype = "dashed") +
  geom_line(data = curve.logistic, aes(x = Games, y = U95), color = "skyblue3", linetype = "dashed")
