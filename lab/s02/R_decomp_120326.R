# ===========================================
# 金融時系列解析 2026年度  第2日  R演習 (2)
# トレンドと季節性: 移動平均, 時系列の分解, 指数平滑化
# 12/03/2026
# ===========================================
# このスクリプトの流れ
#   0. 準備
#   1. シミュレーション: トレンド + 季節性 + ノイズ の系列を作る
#   2. 分解の基本操作 (真の成分が分かっているデータで)
#   3. 実データ: 米国の小売売上高, 日本の消費者物価指数を分解・予測する
#   4. 自分で試す

# 0. 準備 ----
source("fts_utils.R")
options(fts.data_dir = "datasets")
library(forecast)    # ets(), forecast(), snaive()

# 時系列 (ts) を, 成分ごとに縦に並べて描く
plot_components <- function(df, title = NULL) {
  df |>
    pivot_longer(-date, names_to = "component") |>
    mutate(component = fct_inorder(component)) |>
    ggplot(aes(date, value)) +
    geom_line(linewidth = 0.4) +
    facet_wrap(~ component, ncol = 1, scales = "free_y") +
    labs(x = NULL, y = NULL, title = title) +
    theme_fts()
}

# 1. シミュレーション: トレンド + 季節性 + ノイズ の系列を作る ----
# パラメータ (ここを変えて試す)
n_year    <- 12          # 年数 (月次)
slope     <- 0.5         # トレンドの傾き (1か月あたり)
amp       <- 10          # 季節変動の振幅
noise_sd  <- 3           # ノイズの標準偏差

tt <- 1:(12 * n_year)
trend_true    <- 100 + slope * tt
seasonal_true <- amp * sin(2 * pi * tt / 12) + 0.5 * amp * cos(4 * pi * tt / 12)
set.seed(2026)        # LN 第4章と同じ乱数 (図4.3 fig-ma-sim の人工データ)
noise         <- rnorm(length(tt), sd = noise_sd)
y_sim <- ts(trend_true + seasonal_true + noise, start = c(2015, 1), frequency = 12)

plot_ts_acf(y_sim, title = "シミュレーション: トレンド + 季節性 + ノイズ", lag_max = 48)
# ACF: トレンドがあると ACF はゆっくり減衰し, 季節性があると 12 か月周期で波打つ.

# 2. 分解の基本操作 (真の成分が分かっているデータで) ----
## 2.1 移動平均でトレンドを取り出す ----
# LN 第4章 図4.3 (fig-ma-sim) と同じ
# 12 か月の中心化移動平均 (両端は 1/24, 中は 1/12 の重み)
w12 <- c(0.5, rep(1, 11), 0.5) / 12
trend_ma <- stats::filter(y_sim, w12, sides = 2)
tibble(date = as.numeric(time(y_sim)), 原系列 = as.numeric(y_sim),
       移動平均 = as.numeric(trend_ma), 真のトレンド = trend_true) |>
  pivot_longer(-date) |>
  ggplot(aes(date, value, colour = name)) +
  geom_line(na.rm = TRUE) +
  labs(x = NULL, y = NULL, colour = NULL, title = "12 か月中心化移動平均によるトレンドの抽出") +
  theme_fts()

## 2.2 古典的分解 decompose() (加法モデル: 原系列 = トレンド + 季節 + 不規則) ----
dec <- decompose(y_sim, type = "additive")
plot(dec)
# 推定した季節成分と真の季節成分を比べる
tibble(month = 1:12, 推定 = dec$figure, 真の値 = seasonal_true[1:12] - mean(seasonal_true[1:12]))

## 2.3 STL 分解 (局所回帰による分解. 季節パターンの変化も許す) ----
stl_sim <- stl(y_sim, s.window = "periodic")
plot(stl_sim)

# 3. 実データ: 米国の小売売上高, 日本の消費者物価指数を分解・予測する ----
## 3.1 米国の小売売上高 (季節調整前, 月次) ----
um <- load_fts_data("us_macro_monthly") |>
  filter(date >= as.Date("1995-01-01")) |>
  drop_na(retail_nsa)
retail <- to_ts_monthly(um, "retail_nsa") / 1000      # 10億ドル
# LN 第4章 図4.1 (fig-retail) と同じ: 水準と対数
tibble(date = um$date, `水準 (10億ドル)` = as.numeric(retail),
       対数 = as.numeric(log(retail))) |>
  plot_components(title = "米国の小売売上高 (季節調整前, 月次)")
# 水準では季節変動の幅が売上の大きさとともに広がる. 対数をとると幅がほぼ一定になる.
plot_ts_acf(retail, date = um$date, title = "米国の小売売上高 (季節調整前, 10億ドル)", lag_max = 48)

# LN 第4章 図4.2 (fig-retail-month) と同じ: 前月比 (対数の1階差分 ×100) の月別の箱ひげ図
# 前月比にするとトレンドがほぼ消え, 月ごとの違い (季節性) が残る
tibble(月 = factor(cycle(retail)[-1], labels = paste0(1:12, "月")),
       前月比 = 100 * as.numeric(diff(log(retail)))) |>
  ggplot(aes(月, 前月比)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_boxplot(outlier.size = 0.6) +
  labs(x = NULL, y = "前月比 (%)", title = "米国の小売売上高: 月別の前月比") +
  theme_fts()

# 季節変動の大きさが水準に比例 → 乗法モデル (または対数をとって加法モデル)
dec_r <- decompose(retail, type = "multiplicative")
plot(dec_r)
round(dec_r$figure, 3)        # 月ごとの季節指数 (12 月が大きい). LN 第4章 表4.1 (tbl-seasonal-index) と同じ
round(100 * (dec_r$figure[12] - 1))   # 12 月は平均的な月より約何 % 多いか

# LN 第4章 図4.4 (fig-stl-retail) と同じ
stl_r <- stl(log(retail), s.window = 13)
tibble(date = um$date,
       `対数 (原系列)` = as.numeric(log(retail)),
       トレンド = as.numeric(stl_r$time.series[, "trend"]),
       季節成分 = as.numeric(stl_r$time.series[, "seasonal"]),
       不規則成分 = as.numeric(stl_r$time.series[, "remainder"])) |>
  plot_components(title = "米国の小売売上高 (対数) の STL 分解")
# 2020 年春 (コロナ・ショック) の落ち込みは不規則成分に現れる.

## 3.2 日本の消費者物価指数 (総合, 季節調整前) ----
cpi <- load_fts_data("jp_cpi_monthly") |>
  filter(date >= as.Date("2000-01-01"))
cpi_ts <- to_ts_monthly(cpi, "cpi")
# LN 第4章 図4.5 (fig-stl-cpi) と同じ: 対数 ×100 (変化が % で読める) を分解する
stl_c <- stl(100 * log(cpi_ts), s.window = 13)
tibble(date = cpi$date,
       `原系列` = as.numeric(100 * log(cpi_ts)),
       トレンド = as.numeric(stl_c$time.series[, "trend"]),
       季節成分 = as.numeric(stl_c$time.series[, "seasonal"]),
       不規則成分 = as.numeric(stl_c$time.series[, "remainder"])) |>
  plot_components(title = "日本の CPI (対数 ×100) の STL 分解")
# 季節成分は小さい (生鮮食品などによる). 2022 年以降のトレンドの上昇が目立つ.
# 2014 年4月・2019 年10月 (消費税率の引き上げ) の段差は, 不規則成分やトレンドに現れる.

## 3.3 差分でトレンドと季節性を取り除く ----
# LN 第4章 図4.6 (fig-diff-retail) と同じ: 対数, 1階差分, 季節差分, 季節差分 + 1階差分 の ACF
lr <- log(retail)
(plot_acf(lr, 48, title = "対数 (水準)") | plot_acf(diff(lr), 48, title = "1階差分")) /
  (plot_acf(diff(lr, lag = 12), 48, title = "季節差分 (前年同月比)") |
     plot_acf(diff(diff(lr, lag = 12)), 48, title = "季節差分 + 1階差分"))
# 1階差分だけでは 12, 24, ... に季節性の山が残る. 季節差分だけでは ACF の減衰が遅い.
# 両方をとると, ACF は短いラグ (と 12) を除いてほぼ 0 になる (第3日の SARIMA へ).

## 3.4 指数平滑化と Holt–Winters 法による予測 ----
train <- window(retail, end = c(2023, 12))
test  <- window(retail, start = c(2024, 1))
h <- length(test)

hw <- HoltWinters(log(train), seasonal = "additive")
c(alpha = unname(hw$alpha), beta = unname(hw$beta), gamma = unname(hw$gamma))   # 水準・傾き・季節の平滑化係数
hw_fc <- predict(hw, n.ahead = length(test), prediction.interval = TRUE)

# ets(): 指数平滑化を状態空間モデルとして推定し, 型 (誤差・トレンド・季節) を自動で選ぶ
fit_ets <- ets(train, lambda = 0)          # lambda = 0: 対数変換してから当てはめる
fit_ets
fc_ets <- forecast(fit_ets, h = length(test))

# 比較の基準: 季節ナイーブ予測 (去年の同じ月の値をそのまま予測値にする)
fc_sn <- snaive(train, h = h)

# LN 第4章 図4.7 (fig-hw-forecast) と同じ
hw_mean  <- exp(as.numeric(hw_fc[, "fit"]))
ets_mean <- as.numeric(fc_ets$mean)
sn_mean  <- as.numeric(fc_sn$mean)
tibble(date = as.numeric(time(test)), 実績 = as.numeric(test),
       `Holt-Winters` = hw_mean, ETS = ets_mean, `季節ナイーブ` = sn_mean) |>
  pivot_longer(-date) |>
  mutate(name = fct_relevel(name, "実績")) |>
  ggplot(aes(date, value, colour = name, linewidth = name)) +
  geom_line() +
  scale_linewidth_manual(values = c(1, 0.5, 0.5, 0.5), guide = "none") +
  scale_colour_manual(values = c("black", "steelblue", "firebrick", "grey60")) +
  labs(x = NULL, y = "10億ドル", colour = NULL,
       title = "2024 年以降の小売売上高: 予測と実績") +
  theme_fts()

# LN 第4章 表4.2 (tbl-hw-accuracy) と同じ: RMSE (10億ドル), MAPE (%)
acc <- function(f, name) {
  tibble(method = name, rmse = sqrt(mean((f - test)^2)), mape = 100 * mean(abs(f - test) / test))
}
bind_rows(acc(hw_mean, "Holt-Winters (対数, 加法)"),
          acc(ets_mean, paste0(fit_ets$method, " (対数)")),
          acc(sn_mean, "季節ナイーブ"))
# forecast パッケージの accuracy() でも同じ値が得られる
accuracy(fc_ets, test)[, c("RMSE", "MAPE")]

# 4. 自分で試す ----
# (1) 1. の amp を大きくする, noise_sd を大きくする. 2.2 の季節成分の推定精度はどう変わるか.
# (2) 1. のトレンドを曲線 (例: 100 + 0.002 * tt^2) にすると, 移動平均はトレンドを追えるか.
# (3) 3.1 の decompose() を type = "additive" にすると, 不規則成分にどんなパターンが残るか.
# (4) stl() の s.window を 7, 13, "periodic" と変えて, 季節成分の変化の許し方を比べる.
# (5) 3.4 の学習期間の終わりを 2019 年にすると, 2020 年の予測はどうなるか (構造変化).
# (6) decompose() と同じ手順 (中心化移動平均 → 月ごとの平均 → 残り) で, 系列を3つの成分に
#     分ける関数を自分で書き, decompose() の結果と一致するか確かめる (LN 第4章 §古典的分解).
# (7) 公的統計で使われる季節調整法を試す (要パッケージ):
#     library(seasonal); plot(seas(retail))          # X-13ARIMA-SEATS (LN 第4章「発展: 公的統計の季節調整」)
