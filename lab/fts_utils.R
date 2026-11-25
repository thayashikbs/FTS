# ===========================================
# 金融時系列解析 2026年度  共通関数 (fts_utils.R)
# 11/01/2026 作成, 11/03/2026 各回のスクリプトの共通関数を追加
# ===========================================
# 各回の R 演習スクリプトの冒頭で source("fts_utils.R") して使う.
# スライド・レクチャーノートの図も同じ関数で描く.
#
# 使い方:
#   source("fts_utils.R")
#   nk <- load_fts_data("nikkei225_daily")       # tibble (date, close)
#   nk <- nk |> mutate(ret = log_return(close))  # 対数収益率 (%)
#   plot_ts_acf(nk$ret, title = "日経平均の日次収益率")
#
# 収録している関数 (詳しくは各関数の直前のコメント)
#   データ:   load_fts_data, log_return, to_freq_last, to_monthly_last, to_ts_monthly, to_xts
#   要約:     summary_stats, lev_corr
#   作図:     jp_font, theme_fts, acf_tbl, plot_acf, plot_ts_acf, plot_acf_sq_abs,
#             plot_hist_normal, compare_acf, compare_acf_pacf
#   検定・推定結果の表: unit_root_table, adf_stat, coef_table, jo_tbl, jo_rank, alpha_tbl
#   多変量:   roll_cor_fn, ewma_cor
#   状態空間: state_band
#   数値の書式 (レクチャーノートの本文用): fmt, fmt_p
#
# 注意: vars や rugarch などは MASS を読み込むため, dplyr の select() が MASS::select() に
#   隠されることがある. そのときは, パッケージを読み込んだ後に
#   select <- dplyr::select
#   と書く (第5日のスクリプトを参照).

# パッケージ ----
suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
})

# データの置き場所 ----
# 既定は, このファイルと同じフォルダの datasets/ . 別の場所なら
# options(fts.data_dir = "パス") で指定する.
fts_data_dir <- function() {
  getOption("fts.data_dir", default = "datasets")
}

# コアデータを読み込む (CSV → tibble, date 列は Date 型)
load_fts_data <- function(name, dir = fts_data_dir()) {
  path <- file.path(dir, paste0(name, ".csv"))
  if (!file.exists(path)) {
    stop("データが見つかりません: ", path,
         "\n  options(fts.data_dir = \"...\") でデータのフォルダを指定してください.")
  }
  read_csv(path, show_col_types = FALSE) |>
    mutate(date = as.Date(date))
}

# 収益率 ----
# 対数収益率 (既定は % 表示). 先頭は NA になる.
log_return <- function(price, scale = 100) {
  scale * c(NA, diff(log(price)))
}

# 期末の値だけを取り出す (日次 → 週次・月次・四半期・年次)
#   unit: "week" (週の初めの日付), "month", "quarter", "year". 日付は期の初日になる
to_freq_last <- function(df, unit = "month") {
  df |>
    mutate(.period = floor_date(date, unit, week_start = 1)) |>
    group_by(.period) |>
    slice_tail(n = 1) |>
    ungroup() |>
    mutate(date = .period) |>
    dplyr::select(-.period)
}

# 月末の値だけを取り出す (日次 → 月次). to_freq_last(df, "month") と同じ
to_monthly_last <- function(df) to_freq_last(df, "month")

# ts / xts への変換 ----
# 月次の tibble の1列を ts に (開始年月は先頭の日付から決める)
to_ts_monthly <- function(df, col) {
  start <- df$date[1]
  ts(df[[col]], start = c(year(start), month(start)), frequency = 12)
}

# tibble の列を xts に (rugarch など xts を受け取るパッケージ用)
to_xts <- function(df, cols = setdiff(names(df), "date")) {
  xts::xts(as.matrix(df[, cols]), order.by = df$date)
}

# 要約統計量 ----
# 平均・標準偏差・歪度・尖度 (正規分布なら 3)・Jarque–Bera 検定の p 値
summary_stats <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  m <- mean(x)
  s <- sd(x)
  skew <- mean((x - m)^3) / s^3
  kurt <- mean((x - m)^4) / s^4
  jb <- n / 6 * (skew^2 + (kurt - 3)^2 / 4)
  tibble(n = n, mean = m, sd = s, skewness = skew, kurtosis = kurt,
         jb_pvalue = pchisq(jb, df = 2, lower.tail = FALSE))
}

# 作図 ----
# 図の日本語フォント (Windows: メイリオ, Mac: ヒラギノ, その他: Noto Sans CJK JP)
jp_font <- function() {
  switch(Sys.info()[["sysname"]],
         Windows = "Meiryo",
         Darwin  = "Hiragino Sans",
         "Noto Sans CJK JP")
}

theme_fts <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = jp_font()) +
    theme(plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank())
}

# ggplot の既定テーマにする (patchwork でまとめた図の全体タイトルにも効く)
theme_set(theme_fts())

# 標本 ACF / PACF を tibble で返す (ラグ 1 から)
acf_tbl <- function(x, lag_max = 30, type = c("acf", "pacf")) {
  type <- match.arg(type)
  x <- x[!is.na(x)]
  a <- if (type == "acf") {
    acf(x, lag.max = lag_max, plot = FALSE)$acf[-1]
  } else {
    pacf(x, lag.max = lag_max, plot = FALSE)$acf
  }
  tibble(lag = seq_along(a), value = as.numeric(a), n = length(x))
}

# コレログラム (ggplot). 点線は ±1.96/√n (iid の下での 95% の範囲)
plot_acf <- function(x, lag_max = 30, type = c("acf", "pacf"), title = NULL) {
  type <- match.arg(type)
  d <- acf_tbl(x, lag_max, type)
  ci <- 1.96 / sqrt(d$n[1])
  ggplot(d, aes(lag, value)) +
    geom_hline(yintercept = 0, colour = "grey40") +
    geom_hline(yintercept = c(-ci, ci), linetype = "dashed", colour = "steelblue") +
    geom_segment(aes(xend = lag, yend = 0)) +
    labs(x = "ラグ", y = toupper(type), title = title) +
    theme_fts()
}

# 時系列プロット + ACF + PACF を1枚に (モデルの同定でいつも見る3点セット)
#   x が ts 型で date を指定しないときは, 横軸に ts の時点 (例: 1955.0, 1955.083, ...) を使う
plot_ts_acf <- function(x, date = NULL, title = NULL, lag_max = 30) {
  t <- if (!is.null(date)) date else if (is.ts(x)) as.numeric(time(x)) else seq_along(x)
  d <- tibble(t = t, x = as.numeric(x))
  p1 <- ggplot(d, aes(t, x)) +
    geom_line(linewidth = 0.3) +
    labs(x = NULL, y = NULL, title = title) +
    theme_fts()
  p2 <- plot_acf(x, lag_max, "acf")
  p3 <- plot_acf(x, lag_max, "pacf")
  p1 / (p2 | p3) + plot_layout(heights = c(1.2, 1))
}

# 系列, 2乗系列, 絶対値系列の ACF を並べる (ボラティリティ・クラスタリングの確認)
plot_acf_sq_abs <- function(x, lag_max = 30, title = NULL) {
  (plot_acf(x, lag_max, title = "原系列") |
     plot_acf(x^2, lag_max, title = "2乗") |
     plot_acf(abs(x), lag_max, title = "絶対値")) +
    plot_annotation(title = title)
}

# ヒストグラムに同じ平均・分散の正規分布を重ねる (裾の厚さの確認)
plot_hist_normal <- function(x, bins = 80, title = NULL) {
  x <- x[!is.na(x)]
  ggplot(tibble(x = x), aes(x)) +
    geom_histogram(aes(y = after_stat(density)), bins = bins,
                   fill = "grey75", colour = "white") +
    stat_function(fun = dnorm, args = list(mean = mean(x), sd = sd(x)),
                  colour = "firebrick", linewidth = 0.7) +
    labs(x = NULL, y = "密度", title = title) +
    theme_fts()
}

# 理論 ACF (赤い点) と標本 ACF を重ねる. ar と ma を省くと白色ノイズ (理論 ACF = 0)
compare_acf <- function(x, ar = numeric(), ma = numeric(), lag_max = 20, title = NULL) {
  rho <- if (length(ar) + length(ma) == 0) rep(0, lag_max)
         else ARMAacf(ar = ar, ma = ma, lag.max = lag_max)[-1]
  theo <- tibble(lag = 1:lag_max, value = rho)
  plot_acf(x, lag_max, title = title) +
    geom_point(data = theo, colour = "firebrick", size = 1.2)
}

# 理論 ACF・PACF (赤い点) と標本 ACF・PACF を左右に並べる
compare_acf_pacf <- function(x, ar = numeric(), ma = numeric(), lag_max = 20, title = NULL) {
  th_acf  <- tibble(lag = 1:lag_max, value = ARMAacf(ar, ma, lag.max = lag_max)[-1])
  th_pacf <- tibble(lag = 1:lag_max, value = ARMAacf(ar, ma, lag.max = lag_max, pacf = TRUE))
  (plot_acf(x, lag_max, "acf", title = title) +
     geom_point(data = th_acf, colour = "firebrick", size = 1.1)) |
    (plot_acf(x, lag_max, "pacf") +
       geom_point(data = th_pacf, colour = "firebrick", size = 1.1))
}

# レバレッジ効果の確認: 収益率 r[t] と k 期後の変動の大きさ |r[t+k]| の相関 (k = -k_max, ..., k_max)
lev_corr <- function(r, k_max = 10) {
  n <- length(r)
  tibble(k = -k_max:k_max,
         corr = map_dbl(-k_max:k_max, \(k) {
           if (k >= 0) cor(r[1:(n - k)], abs(r[(1 + k):n]))
           else        cor(r[(1 - k):n], abs(r[1:(n + k)]))
         }))
}

# 検定・推定結果の表 ----
# 単位根検定 (ADF, PP, KPSS) の結果を1行にまとめる (urca パッケージを使う)
#   ADF / PP: H0 = 単位根あり (棄却 → 定常の証拠)
#   KPSS    : H0 = 定常       (棄却 → 単位根の証拠)
#   type = "drift" (定数項), "trend" (定数項 + トレンド).
#   lang = "ja" にすると, 列名を日本語にした表示用の表を返す (レクチャーノートで使用)
unit_root_table <- function(x, name, type = c("drift", "trend"), lang = c("en", "ja")) {
  type <- match.arg(type)
  lang <- match.arg(lang)
  x <- as.numeric(na.omit(x))
  adf  <- urca::ur.df(x, type = type, selectlags = "AIC", lags = 12)
  pp   <- urca::ur.pp(x, type = "Z-tau", model = ifelse(type == "drift", "constant", "trend"))
  kpss <- urca::ur.kpss(x, type = ifelse(type == "drift", "mu", "tau"), lags = "short")
  out <- tibble(series = name, type = type,
                adf_stat = adf@teststat[1], adf_cv5 = adf@cval[1, "5pct"],
                pp_stat = pp@teststat, pp_cv5 = pp@cval[1, "5pct"],
                kpss_stat = kpss@teststat, kpss_cv5 = kpss@cval[1, "5pct"]) |>
    mutate(adf_reject = adf_stat < adf_cv5,       # 単位根を棄却?
           pp_reject = pp_stat < pp_cv5,          # 単位根を棄却?
           kpss_reject = kpss_stat > kpss_cv5)    # 定常を棄却?
  if (lang == "en") return(out)
  out |>
    transmute(系列 = series,
              確定項 = ifelse(type == "drift", "定数項", "定数項 + トレンド"),
              `ADF 統計量` = adf_stat, `ADF 5%臨界値` = adf_cv5,
              `ADF: 単位根を棄却` = adf_reject,
              `PP: 単位根を棄却` = pp_reject,
              `KPSS: 定常を棄却` = kpss_reject)
}

# ADF 統計量 (定数項あり, ラグは AIC で選択) と 5% 臨界値
adf_stat <- function(x) {
  t <- urca::ur.df(x, type = "drift", selectlags = "AIC")
  c(stat = t@teststat[1], cv5 = t@cval[1, "5pct"])
}

# rugarch の推定結果を, 係数・標準誤差・p 値の表にする (lang = "ja" で日本語の列名)
coef_table <- function(fit, lang = c("en", "ja")) {
  lang <- match.arg(lang)
  m <- fit@fit$matcoef
  if (lang == "en") {
    tibble(param = rownames(m), estimate = m[, 1], std_error = m[, 2], p_value = m[, 4])
  } else {
    tibble(パラメータ = rownames(m), 推定値 = m[, 1], 標準誤差 = m[, 2], `p 値` = m[, 4])
  }
}

# Johansen のトレース検定 (urca::ca.jo, 2変数) の結果を表にする (r = 0 を上に)
jo_tbl <- function(jo) {
  tibble(帰無仮説 = c("r = 0", "r ≤ 1"),
         トレース統計量 = rev(jo@teststat),
         `臨界値 10%` = rev(jo@cval[, "10pct"]),
         `臨界値 5%` = rev(jo@cval[, "5pct"]),
         `臨界値 1%` = rev(jo@cval[, "1pct"]))
}

# Johansen のトレース検定: 5% 水準で r = 0, r <= 1 を順に検定して決めたランク (2変数)
jo_rank <- function(jo) {
  rej <- rev(jo@teststat > jo@cval[, "5pct"])   # (r = 0, r <= 1)
  if (!rej[1]) 0L else if (!rej[2]) 1L else 2L
}

# urca::cajorls() の結果から, 各式の調整速度 (ect1 の係数) と標準誤差・t 値を取り出す
alpha_tbl <- function(vecm) {
  s <- summary(vecm$rlm)
  tibble(式 = sub("^Response ", "", names(s)),
         調整速度 = map_dbl(s, \(z) z$coefficients["ect1", "Estimate"]),
         標準誤差 = map_dbl(s, \(z) z$coefficients["ect1", "Std. Error"]),
         t値 = map_dbl(s, \(z) z$coefficients["ect1", "t value"]))
}

# 多変量 ----
# 移動窓 (長さ win) の標本相関. 最初の win - 1 個は NA
roll_cor_fn <- function(x, y, win) {
  sapply(seq_along(x), \(t) if (t < win) NA else cor(x[(t - win + 1):t], y[(t - win + 1):t]))
}

# EWMA (指数加重移動平均) による共分散行列の逐次推定 (RiskMetrics の方法, 2変量)
#   Sigma_t = lambda * Sigma_{t-1} + (1 - lambda) * r_{t-1} r_{t-1}'
#   初期値は最初の n_init 個の標本分散・共分散. 返り値: 各時点の2つの分散と相関
ewma_cor <- function(r1, r2, lambda = 0.94, n_init = 50) {
  n <- length(r1)
  s11 <- var(r1[1:n_init]); s22 <- var(r2[1:n_init]); s12 <- cov(r1[1:n_init], r2[1:n_init])
  out <- matrix(NA_real_, n, 3, dimnames = list(NULL, c("var1", "var2", "cor")))
  for (t in 2:n) {
    s11 <- lambda * s11 + (1 - lambda) * r1[t - 1]^2
    s22 <- lambda * s22 + (1 - lambda) * r2[t - 1]^2
    s12 <- lambda * s12 + (1 - lambda) * r1[t - 1] * r2[t - 1]
    out[t, ] <- c(s11, s22, s12 / sqrt(s11 * s22))
  }
  as_tibble(out)
}

# 状態空間 ----
# dlm のフィルター (dlmFilter) または平滑化 (dlmSmooth) の結果から,
# 状態 which の推定値と ±2 標準誤差の帯を取り出す
state_band <- function(res, which = 1) {
  m  <- as.matrix(if (!is.null(res$m)) res$m else res$s)[, which]   # フィルター値は m, 平滑化値は s
  cv <- if (!is.null(res$U.C)) dlm::dlmSvd2var(res$U.C, res$D.C) else dlm::dlmSvd2var(res$U.S, res$D.S)
  se <- sqrt(sapply(cv, \(v) as.matrix(v)[which, which]))
  tibble(est = m, lo = m - 2 * se, hi = m + 2 * se)
}

# 数値の書式 (レクチャーノートの本文で使う) ----
fmt <- function(x, d = 2, big.mark = "") formatC(x, format = "f", digits = d, big.mark = big.mark)
fmt_p <- function(p) ifelse(p < 0.001, "0.001 未満", formatC(p, format = "f", digits = 3))
