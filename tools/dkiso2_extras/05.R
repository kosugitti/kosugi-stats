#@ after 7.3
## MCMCの結果7.1 優越率(FLG1)と閾上率(FLG2)を推定した結果
## MCMCは乱数なので，数値はテキストと少しずれる
sampling2 %>%
  MCMCtoDF() %>%
  MCMCsummary()

## 図7.1 事後分布と事後予測分布(テキストではコード7.3より前に出てくる図)
## コード7.1(事後予測分布を作るコード)を ttest_pred.stan という名前で保存しておく
modelP <- cmdstanr::cmdstan_model("ttest_pred.stan")
samplingP <- modelP$sample(
  data = dataSet,
  chains = 4,
  iter_sampling = 5000,
  iter_warmup = 1000,
  parallel_chains = 4
)
## 左は mu1 の事後分布(パラメータの世界)，右は Xpred1[1]〜Xpred1[8] をまとめた事後予測分布(データの世界)
samplingP %>%
  MCMCtoDF() %>%
  filter(name == "mu1" | str_detect(name, "Xpred1")) %>%
  mutate(name2 = if_else(name == "mu1", "mu1", "Xpred1")) %>%
  ggplot(aes(x = value)) +
  geom_density() +
  facet_wrap(~name2) +
  coord_cartesian(xlim = c(-10, 150))

## 図7.2 データの分布と事後予測分布の視覚的な確認
## 左上の濃い色がもとのデータ(groupA)，ほかの15枚は事後予測分布から取り出した15セット
pred <- samplingP$draws("Xpred1", format = "draws_matrix")
bayesplot::ppc_hist(y = groupA, yrep = pred[1:15, ])

#@ after 7.5
## Rの出力7.1 検定の結果(ここで表示しているのは作った仮想データ)
X1
X2

#@ after 7.6
## MCMCの結果7.2 パラメータリカバリの結果(ttest03.stan の推定結果)
sampling2 %>%
  MCMCtoDF() %>%
  MCMCsummary()

#@ after 7.7
## MCMCの結果7.3 データが3件しかないときのパラメータリカバリ
## コード7.5・7.6と同じ手順で，この設定から仮想データを作って推定する
set.seed(12345)
X1 <- rnorm(N, mu1, sig1)
X2 <- rnorm(N, mu2, sig2)
## 本文の t(2.2337)=0.52828, p=0.6451 になる(X1 - X2 の向きなので t は負に出る)
t.test(X1, X2)
## 差の事後分布を見たいので，第6講のコード6.6 のモデル(ttest02.stan として保存したもの)を使う
dataSet <- list(X1 = X1, X2 = X2, N1 = N, N2 = N)
modelD <- cmdstanr::cmdstan_model("ttest02.stan")
sampling3 <- modelD$sample(
  data = dataSet,
  chains = 4,
  iter_sampling = 5000,
  iter_warmup = 1000,
  parallel_chains = 4
)
sampling3 %>%
  MCMCtoDF() %>%
  MCMCsummary()
