# ===========================================
# 金融時系列解析 2026年度  第1日  R演習 (2)
# 定常性と自己相関関数 (ACF), ノイズの検定
# 11/26/2026
# ===========================================
# このスクリプトの流れ
#   0. 準備
#   1. シミュレーション: 基本的な確率過程の ACF を見る (+ 非定常な成分の標本 ACF)
#   2. 検定の基本操作: 答えが分かっている系列でノイズの検定を試す
#   3. 実データ: 日経平均・ドル円の収益率はノイズか
#   4. 自分で試す

# 0. 準備 ----
source("fts_utils.R")
options(fts.data_dir = "datasets")

# 1. シミュレーション: 基本的な確率過程の ACF を見る ----
# パラメータ (ここを変えて試す)
n     <- 500      # 系列の長さ
theta <- 0.8      # MA(1) の係数
phi   <- 0.8      # AR(1) の係数 (|phi| < 1 で定常)

# 乱数の種: LN 第2章と同じ. 1.〜2. の人工データ (z, x_ma1, x_ar1, ARCH(1) の e) は
# この順に生成するので, 途中に乱数を使う行を足すと LN と数値が合わなくなる.
set.seed(2026)
z <- rnorm(n)                                    # 白色ノイズ (iid 正規)

## 1.1 白色ノイズ ----
plot_ts_acf(z, title = "白色ノイズ (iid 正規)")

## 1.2 ランダムウォーク: 非定常 ----
rw <- cumsum(z)
plot_ts_acf(rw, title = "ランダムウォーク")
# ACF はゆっくりしか減衰しない (定常過程の ACF ではない. 標本 ACF は計算はできる)

## 1.3 MA(1): X_t = Z_t + theta Z_{t-1} ----
x_ma1 <- arima.sim(model = list(ma = theta), n = n)
plot_ts_acf(x_ma1, title = paste0("MA(1), theta = ", theta))
# 理論上の ACF: ラグ1 だけ theta / (1 + theta^2), ラグ2 以降は 0
ARMAacf(ma = theta, lag.max = 5)

## 1.4 AR(1): X_t = phi X_{t-1} + Z_t ----
x_ar1 <- arima.sim(model = list(ar = phi), n = n)
plot_ts_acf(x_ar1, title = paste0("AR(1), phi = ", phi))
# 理論上の ACF: phi^h (指数的に減衰)
ARMAacf(ar = phi, lag.max = 5)

## 1.5 標本 ACF と理論 ACF を重ねる ----
# compare_acf() (理論 ACF と標本 ACF を重ねる) は fts_utils.R で定義
compare_acf(x_ma1, ma = theta, title = "MA(1)") + labs(subtitle = "黒: 標本 ACF, 赤: 理論 ACF")
compare_acf(x_ar1, ar = phi,   title = "AR(1)") + labs(subtitle = "黒: 標本 ACF, 赤: 理論 ACF")

# LN 第2章 図2.2 (fig-basic) と同じ: 4つの過程のサンプルパスと ACF を並べる
path <- function(x, title) {
  ggplot(tibble(t = seq_along(x), x = as.numeric(x)), aes(t, x)) +
    geom_line(linewidth = 0.3) + labs(x = NULL, y = NULL, title = title)
}
(path(z, "白色ノイズ") | compare_acf(z)) /
  (path(rw, "ランダムウォーク") | plot_acf(rw, 20)) /
  (path(x_ma1, paste0("MA(1), θ = ", theta)) | compare_acf(x_ma1, ma = theta)) /
  (path(x_ar1, paste0("AR(1), φ = ", phi)) | compare_acf(x_ar1, ar = phi))

## 1.6 非定常な成分の標本 ACF: トレンドと季節性 ----
# LN 第2章 図2.1 (fig-ap-acf) と同じ: AirPassengers を分解し, トレンド成分と季節成分の ACF を見る
# トレンド → ACF はゆっくり減衰. 季節性 → ACF は 12 か月周期で波打つ.
ap_decomp <- decompose(AirPassengers, type = "multiplicative")
plot_acf(na.omit(ap_decomp$trend), lag_max = 36, title = "トレンド成分") |
  plot_acf(ap_decomp$seasonal, lag_max = 36, title = "季節成分")

# 2. 検定の基本操作: 答えが分かっている系列でノイズの検定を試す ----
# Ljung–Box 検定: H0: rho(1) = ... = rho(h) = 0.  h は ln(n) 程度がよいとされる (Tsay)
h <- round(log(n))
h

Box.test(z,     lag = h, type = "Ljung-Box")   # 白色ノイズ → 棄却されないはず
Box.test(x_ar1, lag = h, type = "Ljung-Box")   # AR(1) → 棄却されるはず

## 2.1 無相関だが独立ではない系列: ARCH(1) ----
# u_t = sigma_t e_t,  sigma_t^2 = alpha0 + alpha1 u_{t-1}^2
alpha0 <- 0.2
alpha1 <- 0.7
e <- rnorm(n)
u <- numeric(n)
u[1] <- e[1] * sqrt(alpha0 / (1 - alpha1))
for (t in 2:n) u[t] <- e[t] * sqrt(alpha0 + alpha1 * u[t - 1]^2)

plot_ts_acf(u, title = "ARCH(1): 系列そのものはほぼ無相関")
# LN 第2章 図2.3 (fig-arch1) と同じ
path(u, "ARCH(1) の人工データ") / plot_acf_sq_abs(u, lag_max = 20, title = "2乗・絶対値には自己相関がある")
Box.test(u,   lag = h, type = "Ljung-Box")     # 原系列: 棄却されにくい
Box.test(u^2, lag = h, type = "Ljung-Box")     # 2乗系列 (McLeod–Li 検定): 棄却される
# → ACF だけ見て「ノイズだ」と言えるのは「無相関」まで. 「独立」とは限らない.

# 3. 実データ: 日経平均・ドル円の収益率はノイズか ----
nk <- load_fts_data("nikkei225_daily") |>
  filter(date >= as.Date("2000-01-01")) |>
  mutate(ret = log_return(close)) |>
  drop_na()
fx <- load_fts_data("usdjpy_daily") |>
  filter(date >= as.Date("2000-01-01")) |>
  mutate(ret = log_return(usdjpy)) |>
  drop_na()

h_real <- round(log(nrow(nk)))
h_real

## 3.1 日経平均 ----
plot_ts_acf(nk$ret, date = nk$date, title = "日経平均の日次収益率 (%)")
Box.test(nk$ret,   lag = h_real, type = "Ljung-Box")
Box.test(nk$ret^2, lag = h_real, type = "Ljung-Box")

## 3.2 ドル円 ----
plot_ts_acf(fx$ret, date = fx$date, title = "ドル円の日次収益率 (%)")
Box.test(fx$ret,   lag = h_real, type = "Ljung-Box")
Box.test(fx$ret^2, lag = h_real, type = "Ljung-Box")

## 3.3 結果を表にまとめる ----
# LN 第2章 表2.1 (tbl-lb) と同じ. h は系列ごとに round(ln(n))
lb_table <- function(x, name) {
  h <- round(log(length(x)))
  tibble(series = name, n = length(x), h = h,
         lb_ret = Box.test(x, lag = h, type = "Ljung-Box")$p.value,
         lb_sq  = Box.test(x^2, lag = h, type = "Ljung-Box")$p.value)
}
bind_rows(
  lb_table(z,      "白色ノイズ (シミュレーション)"),
  lb_table(u,      "ARCH(1) (シミュレーション)"),
  lb_table(nk$ret, "日経平均"),
  lb_table(fx$ret, "ドル円")
)
# lb_ret: 収益率の Ljung–Box 検定の p 値, lb_sq: 2乗系列 (McLeod–Li) の p 値
# 日経平均の収益率は, 系列そのものの自己相関は小さいが, 2乗系列の自己相関は非常に強い.
# → 第4日の GARCH モデルにつながる.

# 4. 自分で試す ----
# (1) 1. の phi を 0.95, 0.3, -0.7, 1 (ランダムウォーク) に変えて, ACF の形がどう変わるか.
# (2) n を 50 と 5000 にして, 標本 ACF のばらつき (点線の幅) がどう変わるか.
#     同じ設定で何回か実行し, 「たまたま点線を超える」ラグがあることも確かめる.
# (3) 2.1 の alpha1 を 0 にすると, 2乗系列の検定結果はどうなるか.
# (4) 3. の期間や系列を変える. 例: 月次の収益率 (to_monthly_last() を使う),
#     原油 (load_fts_data("oil_daily")).
