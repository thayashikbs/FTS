# ===========================================
# 金融時系列解析 2026年度  第2日  R演習 (1)
# ARMA モデル: 同定・推定・診断・予測
# 12/03/2026
# ===========================================
# このスクリプトの流れ
#   0. 準備
#   1. シミュレーション: AR, MA, ARMA の ACF / PACF の形を見る (理論値との比較, ψ 重み)
#   2. 推定・診断・予測の基本操作 (真の値が分かっているデータで)
#   3. 実データ: 日本の鉱工業生産 (前年同月比) に ARMA, 季節 ARMA を当てはめる
#   4. 自分で試す

# 0. 準備 ----
source("fts_utils.R")
options(fts.data_dir = "datasets")
library(forecast)    # auto.arima(), forecast()

# 1. シミュレーション: AR, MA, ARMA の ACF / PACF の形を見る ----
# パラメータ (ここを変えて試す)
n      <- 500
phi_ar <- c(1.3, -0.4)     # AR(2): 特性方程式の解が実数 → ACF は単調に減衰
phi_cy <- c(0.8, -0.7)     # AR(2): 解が複素数 → ACF は振動しながら減衰 (景気循環的)
theta  <- c(0.6, 0.3)      # MA(2)
arma_ar <- 0.8; arma_ma <- -0.4   # ARMA(1,1)

# 乱数の種: LN 第3章と同じ. 人工データ x_ar2, x_cy, x_ma2, x_arma をこの順に生成するので,
# 途中に乱数を使う行を足すと LN と数値が合わなくなる.
set.seed(2026)

## 1.1 AR(2) ----
x_ar2 <- arima.sim(model = list(ar = phi_ar), n = n)
plot_ts_acf(x_ar2, title = "AR(2): phi = (1.3, -0.4)")
# PACF はラグ 2 で切れる. ACF は徐々に減衰する.

x_cy <- arima.sim(model = list(ar = phi_cy), n = n)
plot_ts_acf(x_cy, title = "AR(2): phi = (0.8, -0.7), 複素数の解")

# 特性方程式 1 - phi1 z - phi2 z^2 = 0 の解 (絶対値がすべて 1 より大きければ定常)
roots <- polyroot(c(1, -phi_cy))
roots
Mod(roots)
# 複素数の解のとき, ACF の振動の周期 k = 2 pi / arccos(phi1 / (2 sqrt(-phi2)))
2 * pi / acos(phi_cy[1] / (2 * sqrt(-phi_cy[2])))

## 1.2 MA(2) ----
x_ma2 <- arima.sim(model = list(ma = theta), n = n)
plot_ts_acf(x_ma2, title = "MA(2): theta = (0.6, 0.3)")
# ACF はラグ 2 で切れる. PACF は徐々に減衰する.

## 1.3 ARMA(1,1) ----
x_arma <- arima.sim(model = list(ar = arma_ar, ma = arma_ma), n = n)
plot_ts_acf(x_arma, title = "ARMA(1,1): phi = 0.8, theta = -0.4")
# ACF も PACF も切れない → ACF / PACF だけでは次数を決めにくい.

## 1.4 標本 ACF / PACF を理論値と重ねる ----
# compare_acf_pacf() (理論 ACF・PACF と標本 ACF・PACF を並べる) は fts_utils.R で定義
# LN 第3章 図3.1 (fig-ar-ma) と同じ
compare_acf_pacf(x_ar2, ar = phi_ar, title = "AR(2), 実数解") /
  compare_acf_pacf(x_cy, ar = phi_cy, title = "AR(2), 複素数解") /
  compare_acf_pacf(x_ma2, ma = theta, title = "MA(2)")
compare_acf_pacf(x_arma, ar = arma_ar, ma = arma_ma, title = "ARMA(1,1)")

## 1.5 ψ 重み (インパルス応答): 1単位のショックが j 期後の値に与える影響 ----
# ARMA を MA(∞) で表したときの係数 psi_j. ARMAtoMA() で計算できる (psi_0 = 1)
psi_tbl <- function(ar = numeric(), ma = numeric(), name) {
  tibble(j = 0:15, psi = c(1, ARMAtoMA(ar, ma, lag.max = 15)), model = name)
}
# LN 第3章 図3.2 (fig-psi) と同じ
bind_rows(
  psi_tbl(ar = 0.8, name = "AR(1), φ = 0.8"),
  psi_tbl(ar = arma_ar, ma = arma_ma, name = "ARMA(1,1), φ = 0.8, θ = −0.4"),
  psi_tbl(ar = phi_cy, name = "AR(2), φ = (0.8, −0.7)"),
  psi_tbl(ma = theta, name = "MA(2), θ = (0.6, 0.3)")
) |>
  ggplot(aes(j, psi, colour = model)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_line() + geom_point(size = 1) +
  scale_x_continuous(breaks = 0:15) +
  labs(x = "j (期後)", y = expression(psi[j]), colour = NULL)
# MA(2) は 2 期後で 0 になる. AR(2) の複素数解の場合は振動しながら減衰する.

## 1.6 拡張自己相関関数 (EACF) で ARMA の次数の候補を探す ----
# LN 第3章 (eacf-sim) と同じ
# 表の「o」が作る三角形の頂点 (左上の角) が (p, q) の候補
TSA::eacf(x_arma, ar.max = 5, ma.max = 6)

# 2. 推定・診断・予測の基本操作 (真の値が分かっているデータで) ----
## 2.1 推定 ----
# LN 第3章 (fit-sim) と同じ
fit_11 <- arima(x_arma, order = c(1, 0, 1))
fit_11
# 推定値と真の値 (ar1 = 0.8, ma1 = -0.4) を比べる. s.e. の約2倍の範囲に入っているか.
# 注意: 出力の intercept は定数項 c ではなく平均 mu. c = mu * (1 - ar1 - ... - arp) (LN 第3章 §推定)
c(mu = unname(coef(fit_11)["intercept"]),
  c  = unname(coef(fit_11)["intercept"] * (1 - coef(fit_11)["ar1"])))

## 2.2 次数の選択: AIC / BIC を比べる ----
# LN 第3章 表3.3 (tbl-ic-sim) と同じ
grid <- expand_grid(p = 0:3, q = 0:3)
ic <- grid |>
  mutate(fit = map2(p, q, \(p, q) arima(x_arma, order = c(p, 0, q), method = "ML",
                                                      optim.control = list(maxit = 1000))),
         aic = map_dbl(fit, AIC),
         bic = map_dbl(fit, BIC)) |>
  select(-fit)
ic |> arrange(aic) |> head(5)
ic |> arrange(bic) |> head(5)
# BIC は AIC より小さいモデルを選びやすい.

## 2.3 診断: 残差は白色ノイズか ----
# LN 第3章 図3.3 (fig-diag-sim) と同じ
res <- residuals(fit_11)
plot_ts_acf(res, title = "ARMA(1,1) の残差")
# Ljung–Box 検定. 推定したパラメータの数 (p + q) を fitdf で差し引く
Box.test(res, lag = 10, type = "Ljung-Box", fitdf = 2)
tsdiag(fit_11)

## 2.4 係数を 0 に固定して推定する (有意でない係数を除く) ----
fit_22 <- arima(x_arma, order = c(2, 0, 2))
fit_22
round(sqrt(diag(fit_22$var.coef)), 2)   # 標準誤差: 過大なモデルでは ARMA(1,1) より大きくなる (LN 第3章)
# 例: ar2 と ma2 を 0 に固定 (NA は推定する係数, 順序は ar1, ar2, ma1, ma2, intercept)
arima(x_arma, order = c(2, 0, 2), fixed = c(NA, 0, NA, 0, NA), transform.pars = FALSE)
# Ljung–Box 検定の fitdf には, 固定した係数を除き, 実際に推定した係数の数 (ここでは ar1, ma1 の 2) を使う.

## 2.5 予測 ----
# 予測には forecast パッケージを使う. 予測に使うモデルは, 同じパッケージの Arima() で推定し直す.
# Arima() は内部で arima() を呼んでおり, 推定値は arima() と同じ. そのうえで次の点が便利:
#   - 推定結果を forecast() にそのまま渡せる (予測値と 80%, 95% の予測区間. autoplot() で図にできる)
#   - 平均の代わりにドリフト (include.drift = TRUE) や, Box–Cox 変換 (lambda) を指定できる
#   - 推定したモデルを, 係数を変えずに新しいデータに当てはめ直せる (model 引数. 予測の評価に使う)
# 3. 以降の実データの分析でも Arima() と auto.arima() (どちらも forecast パッケージ) を使う.
fit_11f <- Arima(x_arma, order = c(1, 0, 1))
rbind(arima = coef(fit_11), Arima = coef(fit_11f))   # 推定値は同じ
# 参考: stats の predict() でも予測できる (予測値 pred と標準誤差 se だけを返す)
predict(fit_11, n.ahead = 3)
# LN 第3章 図3.4 (fig-forecast-sim) と同じ
fc <- forecast(fit_11f, h = 20)
autoplot(fc, include = 100) + theme_fts() +
  labs(title = "ARMA(1,1) の予測 (網掛けは 80%, 95% 予測区間)", x = NULL, y = NULL)
# 予測は先に行くほど平均に戻り, 予測区間は一定の幅に近づく (定常過程の性質).

## 2.6 自動選択 (forecast::auto.arima) ----
# auto.arima() は差分をとるか (d) も単位根検定で自動的に決める.
# 定常だと分かっている系列では d = 0 を指定する (指定しないと, 誤って差分をとることがある).
auto.arima(x_arma, d = 0, seasonal = FALSE)

# 3. 実データ: 日本の鉱工業生産 (前年同月比) に ARMA を当てはめる ----
## 3.1 データの準備 ----
jm <- load_fts_data("jp_macro_monthly") |>
  filter(date >= as.Date("1990-01-01")) |>
  drop_na(ip_yoy)
ip <- to_ts_monthly(jm, "ip_yoy")      # 製造業の生産指数, 前年同月比 (%)
# LN 第3章 図3.5 (fig-ip) と同じ
plot_ts_acf(ip, date = jm$date, lag_max = 36, title = "日本の鉱工業生産 (製造業) 前年同月比 (%)")
# ACF はゆっくり減衰, PACF はラグ 1〜2 で大きい → AR(1)〜AR(2), ARMA(1,1) が候補.
# 注: 前年同月比は 12 か月の変化なので, ラグ 12 前後に MA 的な構造が出やすい.
TSA::eacf(ip, ar.max = 5, ma.max = 6)

## 3.2 推定と比較 ----
# LN 第3章 表3.4 (tbl-ip-ic) と同じ
fit_ip_ar2  <- Arima(ip, order = c(2, 0, 0))
fit_ip_arma <- Arima(ip, order = c(1, 0, 1))
fit_ip_auto <- auto.arima(ip, d = 0, seasonal = FALSE)
fit_ip_ar2; fit_ip_arma; fit_ip_auto
tibble(model = c("AR(2)", "ARMA(1,1)", "auto.arima"),
       aic = c(AIC(fit_ip_ar2), AIC(fit_ip_arma), AIC(fit_ip_auto)),
       bic = c(BIC(fit_ip_ar2), BIC(fit_ip_arma), BIC(fit_ip_auto)))
# AIC・BIC では auto.arima の選んだ ARMA(2,1) が最もよい. EACF の示す候補とも合う.
# ただし AR の根が 1 に近く (持続性が強い), 推定値の解釈には注意が要る.

## 3.3 診断 ----
plot_ts_acf(residuals(fit_ip_ar2), title = "AR(2) の残差")
Box.test(residuals(fit_ip_ar2), lag = 24, type = "Ljung-Box", fitdf = 2)

# LN 第3章 図3.6 (fig-ip-res) と同じ: auto.arima が選んだモデルの残差
model_name <- function(f) paste0("ARMA(", f$arma[1], ", ", f$arma[2], ")")
model_name(fit_ip_auto)
res_ip <- residuals(fit_ip_auto)
plot_ts_acf(res_ip, date = jm$date, lag_max = 36, title = paste(model_name(fit_ip_auto), "の残差"))
Box.test(res_ip, lag = 24, type = "Ljung-Box", fitdf = sum(fit_ip_auto$arma[1:2]))
acf(res_ip, lag.max = 12, plot = FALSE)$acf[13]   # ラグ 12 の自己相関 (大きな負の値)
# ラグ 12 に残る負の自己相関は, 前年同月比という変換に由来する
# (12 か月前のショックが, 今月の前年同月比から差し引かれる).

## 3.4 季節 ARMA: ラグ 12 の MA 項を加える ----
# LN 第3章 (ip-sarma) と同じ. 季節性の扱いは第3日の SARIMA で詳しく学ぶ
fit_ip_s <- Arima(ip, order = c(2, 0, 1), seasonal = list(order = c(0, 0, 1), period = 12))
fit_ip_s
c(AIC = AIC(fit_ip_s),
  LB_p = Box.test(residuals(fit_ip_s), lag = 24, type = "Ljung-Box", fitdf = 4)$p.value)
# AIC が下がり, 残差の Ljung–Box 検定でも自己相関なしを棄却しにくくなる.

## 3.5 予測 ----
autoplot(forecast(fit_ip_ar2, h = 12), include = 60) + theme_fts() +
  labs(title = "鉱工業生産 (前年同月比) の 12 か月先予測: AR(2)", x = NULL, y = "%")

## 3.6 参考: 株価の収益率は ARMA の例としては不向き ----
nk_m <- load_fts_data("nikkei225_daily") |>
  filter(date >= as.Date("1990-01-01")) |>
  to_monthly_last() |>
  mutate(ret = log_return(close)) |>
  drop_na()
plot_ts_acf(nk_m$ret, date = nk_m$date, title = "日経平均の月次収益率 (%)")
Box.test(nk_m$ret, lag = 6, type = "Ljung-Box")      # 自己相関なしを棄却できない
# LN 第3章 (nk-arma) と同じ
fit_nk_aic <- auto.arima(nk_m$ret, d = 0, seasonal = FALSE)              # AICc (auto.arima の既定): ARMA(2,3)
fit_nk_bic <- auto.arima(nk_m$ret, d = 0, seasonal = FALSE, ic = "bic")  # BIC: ARMA(0,0) = 白色ノイズ
c(AICc基準 = model_name(fit_nk_aic), BIC基準 = model_name(fit_nk_bic))
round(coef(fit_nk_aic), 2)
# AICc で選ばれた ARMA(2,3) は, AR と MA の係数がほぼ打ち消し合っている (過剰適合).
# 収益率の自己相関は小さく, 罰則の強い BIC では白色ノイズが選ばれる.
# 収益率の「平均」はほとんど予測できない (効率的市場仮説と整合的).
# 一方で, 収益率の「大きさ」には予測可能性がある → 第4日 GARCH.

# 4. 自分で試す ----
# (1) 1. の phi_cy を (0.5, -0.9) や (1.5, -0.7) に変えて, ACF の振動の周期が式と合うか確かめる.
#     また (1.2, 0.3) のように定常でない値を入れると arima.sim はどうなるか.
# (2) n を 100 にして 2.2 の次数選択をやり直す. 真の次数 (1,1) が選ばれる回数はどう変わるか.
# (3) 3. で米国の鉱工業生産の前月比 (us_macro_monthly の indpro から計算) に ARMA を当てはめる:
#     um <- load_fts_data("us_macro_monthly") |> mutate(g = log_return(indpro)) |> drop_na(g)
# (4) 3. の推定期間を 2008 年以前と以後に分けると, 係数は安定しているか.
