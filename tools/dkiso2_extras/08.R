#@ after 10.2
## 推定結果の要約
fit %>%
  MCMCtoDF() %>%
  MCMCsummary()

## 図10.1 比率ベクトルの推定結果(濃い帯は50%確信区間，縦線は中央値)
bayesplot::mcmc_areas(fit$draws("pi"))
