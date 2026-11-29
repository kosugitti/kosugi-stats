#@ after 14.4
## 図14.1 1，2，3パラメータロジスティックモデル
## 3つの項目の困難度は1，-1，2。2PLでは識別力を1，0.8，1.2に，3PLではさらに当て推量を0，0.2，0.3にする
icc <- function(theta, a = 1, b = 0, c = 0) {
  return(c + (1 - c) / (1 + exp(-1.7 * a * (theta - b))))
}
item.set <- tibble(item = c("項目1", "項目2", "項目3"),
                   a = c(1, 0.8, 1.2), b = c(1, -1, 2), c = c(0, 0.2, 0.3))
expand_grid(item.set, theta = seq(-4, 4, length.out = 200)) %>%
  mutate(`1PL` = icc(theta, b = b),
         `2PL` = icc(theta, a = a, b = b),
         `3PL` = icc(theta, a = a, b = b, c = c)) %>%
  pivot_longer(c(`1PL`, `2PL`, `3PL`), names_to = "model", values_to = "pass") %>%
  ggplot(aes(x = theta, y = pass, color = item)) +
  geom_line() +
  facet_wrap(~model, ncol = 1)

## 表14.1 それぞれのパラメータ推定値(EAP)
## 被験者母数と prob が多くて MCMCtoDF() では重いので，$summary() で項目母数だけを要約する(mean が EAP)
est.tbl <- tibble(
  Qid = 1:NCOL(dat),
  b_1PL = fit1$summary("b")$mean,
  a_2PL = fit2$summary("a")$mean,
  b_2PL = fit2$summary("b")$mean,
  a_3PL = fit3$summary("a")$mean,
  b_3PL = fit3$summary("b")$mean,
  c_3PL = fit3$summary("c")$mean
)
est.tbl

## 図14.3 推定値を使って描いた各モデルのICC
expand_grid(est.tbl, theta = seq(-4, 4, length.out = 200)) %>%
  mutate(`1PL` = icc(theta, b = b_1PL),
         `2PL` = icc(theta, a = a_2PL, b = b_2PL),
         `3PL` = icc(theta, a = a_3PL, b = b_3PL, c = c_3PL)) %>%
  pivot_longer(c(`1PL`, `2PL`, `3PL`), names_to = "model", values_to = "y") %>%
  ggplot(aes(x = theta, y = y, color = as.factor(Qid))) +
  geom_line() +
  facet_wrap(~model, ncol = 1) +
  labs(color = "Qid")

## 出力14.1 整然データになったテストデータ(コード14.6と同じ変形を，欠測を入れる前に見たもの)
dat %>%
  rowid_to_column("Pid") %>%
  pivot_longer(-Pid) %>%
  mutate(Qid = str_extract(name, pattern = "\\d+") %>% as.numeric()) %>%
  select(Pid, Qid, value) %>%
  head(20)

#@ after 14.6
## 出力14.2 わざと欠測値を与えた整然データ(先頭20行)
dat.tmp %>% head(20)

#@ after 14.7
## MCMCの結果14.1 被験者1から3の能力値(1人目は1問，2人目は3問が欠測，3人目は欠測なし)
fit2.2 %>%
  MCMCtoDF() %>%
  filter(name %in% c("theta[1]", "theta[2]", "theta[3]")) %>%
  MCMCsummary()
