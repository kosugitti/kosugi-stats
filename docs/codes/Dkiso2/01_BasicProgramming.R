# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------
#  Programmed by kosugitti
#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0
## テキスト「プログラミングの基礎・プログラミングの基礎」の掲載コード(コード番号はテキストと同じ)

# 準備 ----------------------------------------------------------------------

rm(list = ls())


# コード1.1 インデントのないコード ---------------------------------------

data {
int<lower=0> N;
array[N] real y;}
parameters {
real mu;
real<lower=0> sigma;}
model {
for(i in 1:N)
y[i]~normal(mu, sigma);}

# コード1.2 インデントのあるコード ---------------------------------------

data {
  int<lower=0> N;
  array[N] real y;
}

parameters {
  real mu;
  real<lower=0> sigma;
}

model {
    for( i in 1:N ){
        y[i] ~ normal(mu, sigma);
    }
}

# コード2.1 代入操作 ----------------------------------------------

a <- 1
b <- 2
a + b
a <- 3
a + b

# コード2.2 さまざまなデータの型 ----------------------------------------

# 数字をセットで持つvector型，matrix型
x <- c(1, 2, 5, 8, 9)
A <- matrix(c(1, 2, 3, 4, 5, 6), ncol = 2, nrow = 3)
# 型にこだわりなくなんでも収納list型
dataSet <- list(name = c("kosugi","koji"),
                v1 = c(1,2,4,5,3,5,6),
                v2 = matrix(c(1,2,3,4),ncol=2))
# 矩形に整えられたlist型であるdata.frame
df <- data.frame(list(name=c("kosugi","suzuki"),
           V1 = c(176,173),
           V2 = c(83,55)))

# コード2.3 反復操作1 ---------------------------------------------

a <- 0
for (i in 1:4) {
  a <- a + 1
  print(a)
}

# コード2.4 反復操作2 ---------------------------------------------

a <- 0
for (i in c(1, 3, 5, 15, 12)) {
  print(paste(a, "に", i, "を加えます"))
  a <- a + i
  print(a)
}

# コード2.5 反復操作3 ---------------------------------------------

A <- matrix(1:15, ncol = 3, nrow = 5)
for (i in 1:5) {
  for (j in 1:3) {
    print(paste("Aの",i,"行",j,"列目の要素は",A[i,j]))
    A[i, j] <- A[i, j] + (i * j)
  }
}
print(A)

# コード2.6 条件分岐 ----------------------------------------------

egg <- 250
if (egg < 200) {
  print("卵を買います")
} else {
  print("卵を買いません")
}

# コード2.7 論理演算 ----------------------------------------------

X <- 2
X > 3
X < 3
X == 3
X != 3
X > 1 && X < 3
X < 1 || X > 3

# コード2.8 関数を作る基本的な構文 ---------------------------------------

function_name <- function(argument) {
   # function body
   return(value)
}

# コード2.9 引数を1つとる関数 -----------------------------------------

add3 <- function(x) {
  x <- x + 3
  return(x)
}
# 実行例
add3(5)

# コード2.10 引数を2つとる関数 ----------------------------------------

add_numbers <- function(a, b) {
  sum <- a + b
  return(sum)
}
# 実行例
add_numbers(2, 5)

# コード2.11 引数に既定値を与える ---------------------------------------

add_numbers2 <- function(a, b = 1) {
  sum <- a + b
  return(sum)
}
# 実行例
add_numbers2(2, 5)
add_numbers2(4)

# コード2.12 複数の値を戻り値にする --------------------------------------

calculate_values <- function(a, b) {
  sum <- a + b
  diff <- a - b
  # 戻り値として名前付きリストを作成
  result <- list("sum" = sum, "diff" = diff)
  return(result)
}
# 実行例
result <- calculate_values(10, 5)
# 結果を表示
print(result)

# コード2.13 戻り値の中から必要な値を抜き出す ---------------------------------

result <- lm(mpg ~ wt + hp, data = mtcars)
# 一般的な結果の表示
summary(result)
# 構造の確認
str(result)
#　必要な値を抜き出す
result$coefficients
