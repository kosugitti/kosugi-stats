#@ after 5.3
## Rの出力5.1 MCMCサンプルの結果(ごく一部)
## 1行が1回分のサンプル。今のパッケージでは lp__ が先頭に来て，.chain・.iteration・.draw(何本目のチェインの何回目か)の列も付く
## MCMCは乱数なので，数値はテキストと少しずれる
sample

## cmdstanrの出力5.1 MCMCの結果出力(cmdstanrパッケージの場合)
fit1cmdstan

#@ after 5.4
## 図5.4 チェインが絡まない場合(作り物の例)
## 4本のチェインが別々の場所から出発し，それぞれ勝手にさまよう(ランダムウォーク)ようすを乱数で作る
set.seed(8)
start <- c(10000, 3000, -3500, 8000)
bad <- sapply(start, function(s) s + cumsum(rnorm(1000, 0, 200)))
## mcmc_trace に渡すため「反復 × チェイン × パラメータ」の3次元の配列にする
bad <- array(bad, dim = c(1000, 4, 1), dimnames = list(NULL, NULL, "a"))
bayesplot::mcmc_trace(bad)
