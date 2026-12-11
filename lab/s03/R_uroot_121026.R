# ===========================================
# 金融時系列解析 2026年度  第3日  R演習 (2)
# 確率的トレンドと単位根検定 (+ バブルの検出)
# 12/10/2026
# ===========================================
# このスクリプトの流れ
#   0. 準備
#   1. シミュレーション: 単位根過程, 定常 AR, トレンド定常の違いを見る
#      (1.1 単位根に近い AR(1) は見分けにくい)
#   2. 検定の基本操作 (答えが分かっているデータで): ADF, PP, KPSS
#      (2.5 確定項の選び方: ur.df() の F 型の統計量, 2.6 DF-GLS 検定の検出力)
#   3. 実データ: 日経平均・ドル円・日本の10年金利に単位根はあるか
#   4. 自分で試す

# 0. 準備 ----
source("fts_utils.R")
options(fts.data_dir = "datasets")
library(urca)       # ur.df(), ur.pp(), ur.kpss(), ur.ers(), ur.za()
library(tseries)    # adf.test(), kpss.test()
set.seed(2026)

# unit_root_table() (ADF・PP・KPSS 検定を1行にまとめる) は fts_utils.R で定義

# 1. シミュレーション: 単位根過程, 定常 AR, トレンド定常の違いを見る ----
# パラメータ (ここを変えて試す)
n      <- 500
phi    <- 0.9        # 定常 AR(1) の係数
phi_nr <- 0.98       # 単位根に近い AR(1)
drift  <- 0.1        # ドリフト (1期あたりの平均的な増分)

set.seed(2026)   # 人工データを R 演習とレクチャーノートでそろえるための乱数の種
z <- rnorm(n)
x_rw    <- cumsum(z)                                   # ランダムウォーク (単位根)
x_rwd   <- cumsum(drift + z)                           # ドリフト付きランダムウォーク
# トレンド定常: 直線 + AR(1). 同じ乱数 z から作り, 確率的トレンドと比べる (LN 第5章 図5.1)
x_trend <- drift * (1:n) + as.numeric(stats::filter(z, 0.5, method = "recursive"))
x_ar    <- as.numeric(arima.sim(list(ar = phi), n = n))     # 定常 AR(1)
x_near  <- as.numeric(arima.sim(list(ar = phi_nr), n = n))  # 単位根に近い AR(1)

tibble(t = 1:n, `ランダムウォーク` = x_rw, `定常 AR(1), phi = 0.9` = x_ar,
       `AR(1), phi = 0.98` = x_near) |>
  pivot_longer(-t) |>
  ggplot(aes(t, value)) + geom_line(linewidth = 0.3) +
  facet_wrap(~ name, ncol = 1, scales = "free_y") +
  labs(x = NULL, y = NULL, title = "単位根過程と定常過程") + theme_fts()
# phi = 0.98 のパスは, 目で見てもランダムウォークと区別しにくい (検定の検出力も低い).

# LN 第5章 図5.1 (fig-trend-types) と同じ. 破線は直線 drift * t
tibble(t = 1:n, `ドリフト付きランダムウォーク (確率的トレンド)` = x_rwd,
       `トレンド定常 (確定的トレンド + AR(1))` = x_trend) |>
  pivot_longer(-t) |>
  ggplot(aes(t, value)) +
  geom_abline(intercept = 0, slope = drift, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.3) +
  facet_wrap(~ name, ncol = 1) +
  labs(x = NULL, y = NULL, title = "確率的トレンドと確定的トレンド") + theme_fts()
# どちらも右上がりだが, 前者はショックの影響が永続し, 後者はトレンドの周りに戻る.

## 1.1 単位根に近い AR(1) は, 短い系列ではランダムウォークと見分けにくい ----
# LN 第5章 図5.6 (fig-near-unit) と同じ: 同じ乱数から phi = 1, 0.98, 0.9 のパスを作る
set.seed(53)   # 人工データを R 演習とレクチャーノートでそろえるための乱数の種
z100 <- rnorm(100)
ar_path <- function(phi) as.numeric(stats::filter(z100, phi, method = "recursive"))
tibble(t = 1:100, `phi = 1` = ar_path(1), `phi = 0.98` = ar_path(0.98), `phi = 0.9` = ar_path(0.9)) |>
  pivot_longer(-t) |>
  mutate(name = fct_inorder(name)) |>
  ggplot(aes(t, value)) + geom_line(linewidth = 0.3) +
  facet_wrap(~ name, nrow = 1) +
  labs(x = NULL, y = NULL, title = "同じ乱数から作った AR(1) (n = 100)") + theme_fts()

# 2. 検定の基本操作 (答えが分かっているデータで): ADF, PP, KPSS ----
## 2.1 ADF 検定 (urca::ur.df) の出力の読み方 ----
adf_rw <- ur.df(x_rw, type = "drift", selectlags = "AIC", lags = 12)
summary(adf_rw)
# 「Value of test-statistic」の tau2 を, 「Critical values」の 5pct と比べる.
# tau2 > 臨界値 (負の値) なら単位根を棄却できない.
# ur.df() は臨界値だけを表示し, p 値は出さない. 回帰式の対応:
#   z.diff = ΔX_t, z.lag.1 = X_{t-1}, z.diff.lag = ΔX_{t-j}, tt = 時間トレンド
# type = "drift" の phi1 は「定数項 = 0 かつ単位根」の F 型の統計量 (2.5 を参照).

## 2.2 tseries::adf.test (p 値が出る. 定数項 + トレンド付きの回帰) ----
# p 値は臨界値の表を補間して求める. パッケージによって p 値の計算方法が違うので,
# 同じデータでも値が少し異なることがある (MacKinnon (1996) の応答曲面による近似が標準的).
adf.test(x_rw)
suppressWarnings(adf.test(x_ar))   # 「p 値は表示より小さい」(0.01 未満) という警告を抑える

## 2.3 3つの検定の結果を比べる ----
bind_rows(
  unit_root_table(x_rw,    "ランダムウォーク"),
  unit_root_table(x_ar,    "定常 AR(1), phi = 0.9"),
  unit_root_table(x_near,  "AR(1), phi = 0.98"),
  unit_root_table(x_trend, "トレンド定常", type = "trend")
) |> select(series, type, adf_reject, pp_reject, kpss_reject)
# 正しい結論: ランダムウォークは (FALSE, FALSE, TRUE), 定常は (TRUE, TRUE, FALSE).
# phi = 0.98 では単位根を棄却できないことが多い (検出力の問題).
# PP 検定 (ur.pp) と KPSS 検定 (ur.kpss) の確定項は, 定数項のみ ("constant", "mu") か
# 定数項 + トレンド ("trend", "tau") の2つの形だけ. 長期分散の推定に使うラグは
# lags = "short" (4 (T/100)^(1/4)) か "long" (12 (T/100)^(1/4)) で, 結果が変わることがある.
summary(ur.kpss(x_rw, type = "mu", lags = "short"))
summary(ur.kpss(x_rw, type = "mu", lags = "long"))

## 2.4 検出力をシミュレーションで確かめる ----
# LN 第5章 表5.6 (tbl-power) と同じ
set.seed(54)   # 人工データを R 演習とレクチャーノートでそろえるための乱数の種
power_adf <- function(phi, n, n_rep = 200) {
  mean(replicate(n_rep, {
    x <- as.numeric(arima.sim(list(ar = phi), n = n))
    t <- ur.df(x, type = "drift", lags = 1)
    t@teststat[1] < t@cval[1, "5pct"]
  }))
}
expand_grid(phi = c(0.9, 0.95, 0.98), n = c(100, 500)) |>
  mutate(reject_rate = map2_dbl(phi, n, power_adf))
# phi が 1 に近いほど, また n が小さいほど, 単位根を正しく棄却できる確率 (検出力) は下がる.

## 2.5 確定項の選び方: ur.df() の F 型の統計量 ----
# type = "none":  tau1 (単位根)
# type = "drift": tau2 (単位根), phi1 (定数項 = 0 かつ単位根)
# type = "trend": tau3 (単位根), phi2 (定数項 = トレンド = 0 かつ単位根), phi3 (トレンド = 0 かつ単位根)
# 一般的な形 (trend) から順に絞り込む手順 (Dolado et al., 1990; Enders, 2015):
#   1. trend の tau3 で単位根を調べる. 棄却されれば (トレンド) 定常.
#   2. 棄却されなければ phi3 を調べる. 棄却されなければトレンド不要 → drift の tau2, phi1 へ.
#   3. phi3 が棄却されれば (単位根の下でもトレンドが必要), tau3 を標準正規分布の臨界値 (-1.65) と比べる.
summary(ur.df(x_trend, type = "trend", selectlags = "AIC", lags = 12))   # トレンド定常: tau3 で棄却されるはず
summary(ur.df(x_rwd,   type = "trend", selectlags = "AIC", lags = 12))   # ドリフト付き RW: 棄却されないはず
# 実データの例は 3.2.1 (LN 第5章 表5.4).

## 2.6 検出力を高めた検定: DF-GLS (Elliott–Rothenberg–Stock, 1996) ----
# LN 第5章 表5.7 (tbl-power-ers) と同じ: 同じ人工データに ADF と DF-GLS を当て, 棄却率を比べる
# phi = 1 の行はサイズ (単位根が正しいときに誤って棄却する割合. 5% に近いのが望ましい)
reject_two <- function(phi, n = 100, n_rep = 500) {
  r <- replicate(n_rep, {
    x <- if (phi == 1) cumsum(rnorm(n)) else as.numeric(arima.sim(list(ar = phi), n = n))
    adf <- ur.df(x, type = "drift", lags = 1)
    gls <- ur.ers(x, type = "DF-GLS", model = "constant", lag.max = 1)
    c(adf = adf@teststat[1] < adf@cval[1, "5pct"],
      gls = gls@teststat < gls@cval[1, "5pct"])
  })
  tibble(phi = phi, adf = mean(r["adf", ]), df_gls = mean(r["gls", ]))
}
set.seed(1103)   # 人工データを R 演習とレクチャーノートでそろえるための乱数の種
map_dfr(c(1, 0.98, 0.95, 0.9), reject_two)
# DF-GLS は確定項 (定数項) を GLS で先に除くので, 定常な場合の棄却率 (検出力) が ADF より高い.

# 3. 実データ: 日経平均・ドル円・日本の10年金利に単位根はあるか ----
## 3.1 データの準備 (月次) ----
nk_m <- load_fts_data("nikkei225_daily") |>
  filter(date >= as.Date("1990-01-01")) |>
  to_monthly_last() |>
  mutate(log_p = log(close))
fx_m <- load_fts_data("usdjpy_daily") |>
  filter(date >= as.Date("1990-01-01")) |>
  to_monthly_last() |>
  mutate(log_p = log(usdjpy))
jgb_m <- load_fts_data("jgb_yields_daily") |>
  drop_na(jgb10y) |>
  filter(date >= as.Date("1990-01-01")) |>
  to_monthly_last()

plot_ts_acf(nk_m$log_p, date = nk_m$date, title = "日経平均 (対数, 月末値)")
plot_ts_acf(jgb_m$jgb10y, date = jgb_m$date, title = "日本の10年国債利回り (%, 月末値)")

## 3.2 水準と差分に検定を当てる ----
# LN 第5章 表5.8 (tbl-unitroot-real) と同じ
bind_rows(
  unit_root_table(nk_m$log_p,          "日経平均 (対数)",        "trend"),
  unit_root_table(diff(nk_m$log_p),    "日経平均 (対数差分)",    "drift"),
  unit_root_table(fx_m$log_p,          "ドル円 (対数)",          "drift"),
  unit_root_table(diff(fx_m$log_p),    "ドル円 (対数差分)",      "drift"),
  unit_root_table(jgb_m$jgb10y,        "10年金利",               "drift"),
  unit_root_table(diff(jgb_m$jgb10y),  "10年金利 (差分)",        "drift")
) |> select(series, type, adf_stat, adf_cv5, adf_reject, pp_reject, kpss_reject)
# 日経平均・ドル円: 水準では単位根を棄却できず, 差分では棄却する → I(1) 過程とみなせる.
# 10年金利: ADF は単位根を棄却するが, PP は棄却せず, KPSS は定常を棄却する (結論が分かれる).
#   1990 年以降ほぼ一貫して低下した後に反転しており, 「定数項のみ」の定式化が合わない.
#   金利は理論上は発散しないが, 標本期間では単位根過程と区別しにくいことが多い.
# 日経平均の差分でも KPSS が定常を棄却する: ボラティリティの変化や構造変化があると,
#   KPSS 検定は定常性を棄却しやすい. 検定は1つに頼らず, 図と合わせて判断する.

### 3.2.1 10年金利: 確定項の形によって結論が変わる ----
# LN 第5章 表5.4 (tbl-adf-jgb) と同じ: 3つの形の ADF 検定. 括弧内は 5% 臨界値
jgb_adf <- map(c(none = "none", drift = "drift", trend = "trend"),
               \(ty) ur.df(jgb_m$jgb10y, type = ty, selectlags = "AIC", lags = 12))
adf_cell <- function(t, nm) paste0(fmt(t@teststat[1, nm]), " (", fmt(t@cval[nm, "5pct"]), ")")
tibble(form = c("none", "drift", "trend"),
       tau  = c(adf_cell(jgb_adf$none, "tau1"), adf_cell(jgb_adf$drift, "tau2"),
                adf_cell(jgb_adf$trend, "tau3")),
       phi1 = c("-", adf_cell(jgb_adf$drift, "phi1"), "-"),
       phi2 = c("-", "-", adf_cell(jgb_adf$trend, "phi2")),
       phi3 = c("-", "-", adf_cell(jgb_adf$trend, "phi3")))
# drift では単位根を棄却 (tau2), trend では棄却できない (tau3). phi3 は棄却されるので,
# 2.5 の手順では「単位根 + トレンド (水準に2次のトレンド)」となるが, 金利の性質からは考えにくい.
# 長期にわたる金利の低下という期間特有の動きを, トレンドの項が拾ったためと考えられる.

## 3.3 バブルの検出: 爆発的な (explosive) 単位根検定 ----
# 右側検定 (対立仮説: phi > 1). Phillips–Shi–Yu (2015) の GSADF 検定 (exuber パッケージ).
# 1980 年代後半の日本の株価バブルの期間を含むデータで試す.
if (requireNamespace("exuber", quietly = TRUE)) {
  nk_bub <- load_fts_data("nikkei225_daily") |>
    filter(date >= as.Date("1980-01-01"), date < as.Date("1995-01-01")) |>
    to_monthly_last()
  rad <- exuber::radf(log(nk_bub$close), lag = 1)
  cv  <- exuber::radf_mc_cv(nrow(nk_bub), seed = 2026)   # モンテカルロで臨界値
  print(summary(rad, cv = cv))
  stamp <- exuber::datestamp(rad, cv = cv)[[1]]          # バブルと判定された期間 (行番号)
  smry <- summary(rad, cv = cv)[[1]]
  print(smry |> filter(stat == "gsadf"))                 # GSADF 統計量と臨界値 (LN 第5章の本文の値)
  bub_periods <- tibble(start = nk_bub$date[stamp$Start], end = nk_bub$date[stamp$End])
  print(bub_periods)
  # 逐次的な検定統計量 (BSADF) と臨界値. 統計量が臨界値を上回る期間がバブルと判定される
  bsadf <- tibble(date = tail(nk_bub$date, length(rad$bsadf)),
                  bsadf = as.numeric(rad$bsadf),
                  cv95 = tail(as.numeric(cv$bsadf_cv[, "95%"]), length(rad$bsadf)))
  # LN 第5章 図5.7 (fig-bubble) と同じ: 上は日経平均 (対数目盛), 下は BSADF. 網掛けはバブルと判定された期間
  p_top <- ggplot(nk_bub, aes(date, close)) +
    # 対数目盛では ±Inf が使えないので, 帯の上下はデータの最小値・最大値にする
    geom_rect(data = bub_periods, aes(xmin = start, xmax = end,
                                      ymin = min(nk_bub$close), ymax = max(nk_bub$close)),
              inherit.aes = FALSE, fill = "firebrick", alpha = 0.15) +
    geom_line() + scale_y_log10() +
    labs(x = NULL, y = "日経平均", title = "日経平均 (1980〜94年) のバブルの検出 (PSY 検定)")
  p_bot <- ggplot(bsadf, aes(date)) +
    geom_rect(data = bub_periods, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "firebrick", alpha = 0.15) +
    geom_line(aes(y = bsadf)) +
    geom_line(aes(y = cv95), colour = "firebrick", linetype = "dashed") +
    labs(x = NULL, y = "BSADF (赤破線: 95% 臨界値)")
  print(p_top / p_bot)
} else {
  message("exuber パッケージがないので 3.3 は省略 (install.packages(\"exuber\"))")
}

# 4. 自分で試す ----
# (1) 2.4 の phi に 0.99 を加え, n を 1000 にすると検出力はどうなるか.
# (2) 1. の x_trend に ADF 検定を type = "drift" (トレンド項なし) で当てると, どう誤るか.
# (3) 3. を日次データで行う. 結論は月次と変わるか.
# (4) 米国の10年金利 (load_fts_data("us_rates_daily") の us10y) でも同じ検定を行う.
# (5) 3.3 の期間を 2010 年以降に変えて, 近年の株価上昇がバブルと判定されるか試す.
# (6) 10年金利に, 構造変化を考慮した Zivot–Andrews 検定を当てる:
#     summary(ur.za(jgb_m$jgb10y, model = "both", lag = 2)). 推定された変化の時点はいつか.
# (7) 3.2 の系列に DF-GLS 検定 (ur.ers(x, type = "DF-GLS", model = "constant")) を当て, ADF と比べる.
