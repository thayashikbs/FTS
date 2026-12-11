# ===========================================
# 金融時系列解析 2026年度  第3日  R演習 (1)
# ARIMA / SARIMA モデル: 同定・推定・診断・予測
# 12/10/2026
# ===========================================
# このスクリプトの流れ
#   0. 準備
#   1. シミュレーション: ARIMA と SARIMA のパスと ACF を見る
#   2. 推定・診断・予測の基本操作 (真の値が分かっているデータで)
#   3. 実データ: 日本の消費者物価指数, 米国の小売売上高を SARIMA で予測する
#   4. 自分で試す

# 0. 準備 ----
source("fts_utils.R")
options(fts.data_dir = "datasets")
library(forecast)    # Arima(), auto.arima(), forecast(), accuracy()
set.seed(2026)

# 1. シミュレーション: ARIMA と SARIMA のパスと ACF を見る ----
# パラメータ (ここを変えて試す)
n     <- 240          # 月次で 20 年
phi   <- 0.5          # ARIMA(1,1,0) の AR 係数
Phi   <- 0.8          # 季節 AR(1) の係数 (周期 12)
Theta_sma <- 0.8      # 季節 MA(1) の係数 (周期 12)
theta <- -0.4; Theta <- -0.6   # SARIMA(0,1,1)x(0,1,1)_12 (航空機モデル) の係数

## 1.1 ARIMA(1,1,0): 差分をとると AR(1) になる ----
# LN 第5章 図5.2 (fig-arima110) と同じ
set.seed(51)   # 人工データを R 演習とレクチャーノートでそろえるための乱数の種
x_arima <- arima.sim(model = list(order = c(1, 1, 0), ar = phi), n = n)
plot_ts_acf(x_arima, title = "ARIMA(1,1,0)", lag_max = 24)
plot_ts_acf(diff(x_arima), title = "ARIMA(1,1,0) の1階差分 = AR(1)", lag_max = 24)
# 原系列の ACF はほとんど減衰しない → 差分をとる目安.

## 1.2 季節 AR(1) と季節 MA(1): 季節の次数の見分け方 ----
# 季節 AR(1): X_t = Phi X_{t-12} + Z_t,  季節 MA(1): X_t = Z_t + Theta Z_{t-12}
# 季節モデルは「ラグ 11 までの係数が 0 の AR(12), MA(12)」として arima.sim() で作れる
# LN 第5章 図5.4 (fig-seasonal-acf) と同じ. 赤い点は理論値 (compare_acf_pacf() は fts_utils.R で定義)
set.seed(1101)   # 人工データを R 演習とレクチャーノートでそろえるための乱数の種
x_sar <- arima.sim(model = list(ar = c(rep(0, 11), Phi)), n = n)
set.seed(1102)
x_sma <- arima.sim(model = list(ma = c(rep(0, 11), Theta_sma)), n = n)
compare_acf_pacf(x_sar, ar = c(rep(0, 11), Phi), lag_max = 48, title = "季節 AR(1)")
compare_acf_pacf(x_sma, ma = c(rep(0, 11), Theta_sma), lag_max = 48, title = "季節 MA(1)")
# 季節 AR(1): ACF はラグ 12, 24, 36, ... で Phi, Phi^2, Phi^3 と減衰し, PACF はラグ 12 だけ.
# 季節 MA(1): ACF はラグ 12 だけ (Theta / (1 + Theta^2)), PACF は季節のラグで減衰 (符号が交互).
# 季節のラグの間 (ラグ 1〜11) には自己相関がない.
# (参考) 1.3 の Arima() + simulate() や, astsa パッケージの sarima.sim() でも季節モデルのパスを作れる.

## 1.3 航空機モデル: SARIMA(0,1,1)x(0,1,1), 周期 12 ----
# (1 - B)(1 - B^12) X_t = (1 + theta B)(1 + Theta B^12) Z_t
# Box and Jenkins (1970) が国際線の航空旅客数 (AirPassengers) の対数に当てはめたことから,
# 「航空機モデル」(airline model) と呼ばれる. 季節性のある月次データの定番の基準モデル.
# LN 第5章 図5.3 (fig-airline) と同じ
#
# 作り方: forecast::Arima() で係数を固定したモデルを作り, simulate() でパスを生成する.
#   - Arima() には, モデルの「入れ物」として適当なデータ (ここでは 0 を並べた月次の系列) を渡す
#   - fixed = には係数を ar1, ..., ma1, ..., sar1, ..., sma1, ... の順に, 係数の個数だけ並べる.
#     名前は使われず, 並び順で対応する. ここでは ma1 = theta, sma1 = Theta の2つ
#   - R の MA 多項式は (1 + theta B) の形. theta = -0.4 は (1 - 0.4 B) のこと
#   - 誤差の分散 sigma2 はダミーのデータから計算されてしまうので, 自分で設定する
#   - simulate(..., future = FALSE) で, ダミーのデータの続きではない新しいパスを作る
air_spec <- Arima(ts(rep(0, 100), frequency = 12),
                  order = c(0, 1, 1), seasonal = c(0, 1, 1), fixed = c(theta, Theta))
air_spec$sigma2 <- 1
set.seed(52)   # 人工データを R 演習とレクチャーノートでそろえるための乱数の種
x_air <- simulate(air_spec, nsim = n, future = FALSE)
x_air <- ts(as.numeric(x_air) + 100, start = c(2000, 1), frequency = 12)
plot_ts_acf(x_air, title = "SARIMA(0,1,1)x(0,1,1)_12", lag_max = 36)
plot_ts_acf(diff(diff(x_air, lag = 12)), title = "季節差分と1階差分をとった系列", lag_max = 36)
# 差分後の ACF: ラグ 1 とラグ 12 (とその両隣 11, 13) に値が残る → MA(1) x 季節 MA(1).
#
# 同じ方法で, AR の項を含むモデルも作れる. 例: SARIMA(1,1,1)x(1,1,1)_12
#   spec2 <- Arima(ts(rep(0, 100), frequency = 12), order = c(1, 1, 1), seasonal = c(1, 1, 1),
#                  fixed = c(0.5, -0.4, 0.3, -0.2))   # 並びは ar1, ma1, sar1, sma1
#   spec2$sigma2 <- 1
#   x2 <- simulate(spec2, nsim = n, future = FALSE)

## 1.4 (参考) 航空機モデルのパスを自分で組み立てる ----
# simulate() の中で何をしているかを確かめたい人向け.
# 右辺の MA 多項式を展開すると (1 + theta B)(1 + Theta B^12) = 1 + theta B + Theta B^12 + theta Theta B^13.
# この MA 部分 (差分した系列) を作り, 季節差分と1階差分の逆 (和分) で原系列に戻す.
z <- rnorm(n + 13)
ma_part <- stats::filter(z, filter = c(1, theta, rep(0, 10), Theta, theta * Theta),
                         sides = 1)
w <- na.omit(ma_part)                                    # 差分した系列 (MA 部分)
x_air2 <- diffinv(diffinv(w, lag = 12), lag = 1) + 100   # 和分して原系列に戻す
x_air2 <- ts(tail(x_air2, n), start = c(2000, 1), frequency = 12)
plot_ts_acf(diff(diff(x_air2, lag = 12)), title = "自分で組み立てたパス (差分後)", lag_max = 36)
# 1.3 と同じ性質のパスになる (乱数の使い方が違うので, 値そのものは異なる).

# 2. 推定・診断・予測の基本操作 (真の値が分かっているデータで) ----
## 2.1 推定: 次数を正しく指定した場合 ----
fit_air <- Arima(x_air, order = c(0, 1, 1), seasonal = c(0, 1, 1))
fit_air
# 推定値と真の値 (ma1 = -0.4, sma1 = -0.6) を比べる.
# 注: 差分をとるモデルでは定数項 (平均) は推定されない. stats::arima() は d >= 1 のとき
#     include.mean を無視する. d = 1 でドリフトを入れるには Arima(..., include.drift = TRUE).

## 2.2 診断 ----
checkresiduals(fit_air, lag = 24, plot = FALSE)   # Ljung–Box 検定 (自由度は自動で調整)
plot_ts_acf(residuals(fit_air), title = "SARIMA の残差", lag_max = 36)

## 2.3 自動選択 ----
# LN 第5章 図5.3 の後の auto.arima() (auto-airline) と同じ
fit_auto_air <- auto.arima(x_air)
fit_auto_air
arimaorder(fit_auto_air)                                   # 選ばれた次数 (p, d, q, P, D, Q, 周期)
all(arimaorder(fit_auto_air)[1:6] == c(0, 1, 1, 0, 1, 1))  # 真のモデルと一致したか
# 季節差分 (D) と差分 (d) も検定で自動的に決める. 真のモデルと一致するとは限らない.
ndiffs(x_air)    # 通常の差分の次数 (KPSS 検定を繰り返す)
nsdiffs(x_air)   # 季節差分の次数 (季節性の強さの指標で判定)
# 既定の探索は網羅的ではない: stepwise = TRUE (段階的な探索), 長い系列では approximation = TRUE.
# 次数の上限も既定で max.p = 5, max.q = 5, max.P = 2, max.Q = 2, max.order = 5 (p + q + P + Q).
# 定数項は d + D = 0 なら平均, d + D = 1 ならドリフトとして候補に入り, d + D >= 2 では入らない.

## 2.4 予測 ----
autoplot(forecast(fit_air, h = 36), include = 96) + theme_fts() +
  labs(title = "SARIMA の 36 か月先予測", x = NULL, y = NULL)
# 非定常 (和分) モデルでは, 予測区間は先に行くほど広がり続ける (定常 ARMA との違い).

# 3. 実データ: 日本の消費者物価指数, 米国の小売売上高を SARIMA で予測する ----
## 3.1 日本の CPI (総合, 季節調整前) ----
cpi <- load_fts_data("jp_cpi_monthly") |>
  filter(date >= as.Date("2000-01-01"))
cpi_ts <- to_ts_monthly(cpi, "cpi")
log_cpi <- log(cpi_ts)

plot_ts_acf(log_cpi, date = cpi$date, title = "日本の CPI (対数)", lag_max = 36)
plot_ts_acf(diff(log_cpi) * 100, title = "前月比 (%)", lag_max = 36)
plot_ts_acf(diff(diff(log_cpi, lag = 12)) * 100, title = "季節差分 + 1階差分", lag_max = 36)

## 3.2 学習期間で推定し, その後の期間で予測精度を確かめる ----
train <- window(log_cpi, end = c(2023, 12))
test  <- window(log_cpi, start = c(2024, 1))

fit_c_air  <- Arima(train, order = c(0, 1, 1), seasonal = c(0, 1, 1))
fit_c_auto <- auto.arima(train)
fit_c_air; fit_c_auto
# auto.arima() は d = 2 (2階差分) を選ぶ: 物価上昇率 (1階差分) 自体にトレンドがあるとみなした.
# 注: 差分の次数が違うモデルどうしの AIC は, 通常, そのままでは比べられない (尤度を計算する系列が違うため).
#     auto.arima() は d を単位根検定で先に決め, 同じ d のモデルの中でだけ AICc を比べている.
#     そこで, 学習に使っていない期間の予測精度で比べる.

checkresiduals(fit_c_air, lag = 24, plot = FALSE)

fc_air  <- forecast(fit_c_air,  h = length(test))
fc_auto <- forecast(fit_c_auto, h = length(test))
# LN 第5章 表5.1 (tbl-cpi-acc) と同じ (対数 CPI. 0.01 がおよそ 1% に当たる)
rbind(航空機モデル = accuracy(fc_air,  test)["Test set", c("RMSE", "MAE")],
      auto.arima   = accuracy(fc_auto, test)["Test set", c("RMSE", "MAE")])

# LN 第5章 図5.5 (fig-cpi-forecast) と同じ
autoplot(fc_air, include = 72) +
  autolayer(test, series = "実績") +
  theme_fts() +
  labs(title = "日本の CPI (対数): 2024 年以降の予測と実績", x = NULL, y = NULL)
# 2022 年以降の物価上昇局面を学習期間に含めても, その後の動き (トレンドの変化) を
# 外挿だけで予測するのは難しい. 予測区間の幅にも注目する.

## 3.3 米国の小売売上高 (季節調整前) ----
um <- load_fts_data("us_macro_monthly") |>
  filter(date >= as.Date("2010-01-01")) |>
  drop_na(retail_nsa)
log_retail <- log(to_ts_monthly(um, "retail_nsa"))
fit_r <- auto.arima(log_retail)
fit_r
checkresiduals(fit_r, lag = 24, plot = FALSE)
autoplot(forecast(fit_r, h = 24), include = 72) + theme_fts() +
  labs(title = "米国の小売売上高 (対数) の 24 か月先予測", x = NULL, y = NULL)
# 2020 年春の急落は, 残差の外れ値として残る (残差の正規性の検定は棄却されやすい).

# 4. 自分で試す ----
# (1) 1.2 の Phi を 0.3, -0.5 に, Theta_sma を -0.8 にすると, ACF・PACF の季節ラグでの形はどう変わるか.
#     季節ランダムウォーク (1 - B^12) X_t = Z_t の標本 ACF も描いてみる:
#     x_srw <- ts(diffinv(rnorm(n), lag = 12), frequency = 12); plot_ts_acf(x_srw, lag_max = 48)
# (2) 1.3 の n を 120 にして 2.3 の auto.arima() を何回か実行する. 正しい次数が選ばれる頻度は.
#     auto.arima(x_air, stepwise = FALSE, approximation = FALSE) (時間がかかる) では選ばれるモデルが変わるか.
# (3) 3.2 の学習期間の終わりを 2019 年 12 月や 2021 年 12 月にすると, 予測はどう変わるか.
# (4) 3.2 で, 消費税率の引き上げ (2014 年4月, 2019 年10月) を説明変数 (ダミー変数) として
#     Arima(..., xreg = ) に入れてみる (第3日 R演習 (3) の「ARIMA 誤差付き回帰」を参照).
