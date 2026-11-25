# ===========================================
# 金融時系列解析 2026年度  第1日  R演習 (1)
# 時系列データの扱いと, 金融時系列の実証的特徴
# 11/26/2026
# ===========================================
# このスクリプトの流れ
#   0. 準備
#   1. R で日付と時系列を扱う
#   2. シミュレーション: もし収益率が「iid 正規分布」なら
#   3. 実データ: 日経平均とドル円の収益率を調べる (stylized facts)
#      (LN 第1章の図表はすべてこの節で再現できる. 各図の前に対応を書いた)
#   4. 自分で試す

# 0. 準備 ----
# fts_utils.R と datasets/ フォルダを, このスクリプトと同じフォルダに置く.
# (RStudio / Positron では, メニューの Session > Set Working Directory >
#  To Source File Location で作業フォルダをこのスクリプトの場所にする)
source("fts_utils.R")
options(fts.data_dir = "datasets")
set.seed(2026)

# 1. R で日付と時系列を扱う ----

## 1.1 日付 (Date 型) ----
d <- as.Date("2026-11-26")
d
class(d)
d + 7                                   # 1週間後
seq(d, by = "month", length.out = 3)    # 毎月の日付
weekdays(d)
as.numeric(d)                           # 中身は 1970-01-01 からの日数

## 1.2 日時 (POSIXct 型) ----
t1 <- as.POSIXct("2026-11-26 16:15:00", tz = "Asia/Tokyo")
t2 <- as.POSIXct("2026-11-26 17:55:00", tz = "Asia/Tokyo")
t2 - t1                                 # 時間差 (difftime 型)
difftime(t2, t1, units = "mins")

## 1.3 ts 型: 等間隔の時系列 (月次・四半期など) ----
# 例: 国際線の航空旅客数 (月次, 1949〜1960)
ap <- AirPassengers
class(ap)
start(ap); end(ap); frequency(ap)
window(ap, start = c(1955, 1), end = c(1955, 12))
plot(ap, main = "AirPassengers (月次)", ylab = "千人", family = jp_font())

## 1.4 tibble で持ち, 必要なときに ts / xts に変換する ----
# 本授業では, データは tibble (date 列 + 値の列) で読み込み,
# モデルのパッケージが求める形 (ts や xts) にその都度変換する.
nk <- load_fts_data("nikkei225_daily")       # 日経平均 (日次終値)
nk
nk_xts <- to_xts(nk)                          # xts 型 (日付付きの行列)
head(nk_xts)

# 2. シミュレーション: もし収益率が「iid 正規分布」なら ----
# 実データを見る前に, 「何の特徴もない」系列がどう見えるかを確認しておく.
# パラメータ (ここを変えて試す)
n_sim  <- 2500        # 長さ (日次で約10年)
sd_sim <- 1.3         # 標準偏差 (%)

r_iid <- rnorm(n_sim, mean = 0, sd = sd_sim)
price_iid <- 10000 * exp(cumsum(r_iid / 100))  # 収益率を積み上げた「価格」

plot_ts_acf(price_iid, title = "シミュレーション: iid 正規収益率から作った価格")
plot_ts_acf(r_iid, title = "シミュレーション: iid 正規収益率")
plot_acf_sq_abs(r_iid, title = "iid 正規収益率: 2乗・絶対値にも自己相関はない")
plot_hist_normal(r_iid, title = "iid 正規収益率の分布 (赤: 正規分布)")
summary_stats(r_iid)   # 尖度 ≒ 3, JB 検定の p 値は大きい

# 3. 実データ: 日経平均とドル円の収益率を調べる ----

## 3.1 データの準備 ----
nk <- load_fts_data("nikkei225_daily") |>
  filter(date >= as.Date("2000-01-01")) |>
  mutate(ret = log_return(close)) |>     # 日次の対数収益率 (%)
  drop_na()

fx <- load_fts_data("usdjpy_daily") |>
  filter(date >= as.Date("2000-01-01")) |>
  mutate(ret = log_return(usdjpy)) |>
  drop_na()

# 比較用: 日経平均と同じ長さ・同じ標準偏差の iid 正規の人工データ
# (LN 第1章と同じ乱数. 2. の r_iid とは長さと標準偏差が違う)
set.seed(2026)
r_iid_nk <- rnorm(nrow(nk), mean = 0, sd = sd(nk$ret))

## 3.2 価格は非定常, 収益率は平均の周りを動く ----
# LN 第1章 図1.1 (fig-nk-price-ret) と同じ
(ggplot(nk, aes(date, close)) + geom_line(linewidth = 0.3) + labs(x = NULL, y = "終値 (円)")) /
  (ggplot(nk, aes(date, ret)) + geom_line(linewidth = 0.2) + labs(x = NULL, y = "収益率 (%)"))

plot_ts_acf(nk$close, date = nk$date, title = "日経平均 (終値)")
plot_ts_acf(nk$ret, date = nk$date, title = "日経平均の日次対数収益率 (%)")
# 価格の ACF はゆっくりしか減衰しない. 収益率の ACF はほぼ 0.

# LN 第1章 図1.2 (fig-acf-raw) と同じ: 日経平均とドル円の収益率の標本 ACF
plot_acf(nk$ret, title = "日経平均") | plot_acf(fx$ret, title = "ドル円")

## 3.3 裾が厚い (正規分布より極端な値が出やすい) ----
# LN 第1章 図1.3 (fig-hist) と同じ: ヒストグラム (赤: 同じ平均・分散の正規分布) と Q-Q プロット
p_hist <- plot_hist_normal(nk$ret, title = "日経平均の日次収益率") +
  coord_cartesian(xlim = c(-8, 8))
p_qq <- ggplot(tibble(r = nk$ret), aes(sample = r)) +
  stat_qq(size = 0.4) +
  stat_qq_line(colour = "firebrick") +
  labs(x = "正規分布の分位点", y = "標本の分位点", title = "Q-Q プロット")
p_hist | p_qq

# LN 第1章 表1.2 (tbl-stats) と同じ
bind_rows(
  summary_stats(nk$ret)    |> mutate(series = "日経平均"),
  summary_stats(fx$ret)    |> mutate(series = "ドル円"),
  summary_stats(r_iid_nk)  |> mutate(series = "iid 正規 (シミュレーション)")
) |> relocate(series)
# 尖度が 3 を大きく上回る. JB 検定は正規性を強く棄却する.
# 注: パッケージによっては「尖度 - 3」(超過尖度. 正規分布で 0) を返す (例: psych::describe()).
#     summary_stats() の kurtosis は正規分布で 3 になる定義 (LN 第1章 §裾が厚い).

## 3.4 収益率そのものに自己相関はほとんどないが, 大きさ (2乗・絶対値) にはある ----
# LN 第1章 図1.4 (fig-clustering) と同じ
plot_acf_sq_abs(nk$ret, title = "日経平均: ボラティリティ・クラスタリング")
plot_acf_sq_abs(fx$ret, title = "ドル円: ボラティリティ・クラスタリング")

# 大きな変動の時期が固まって現れる様子を, 時系列で見る
# LN 第1章 図1.5 (fig-volatility-ts) と同じ: 日経平均と iid 正規の人工データを比べる
bind_rows(
  tibble(date = nk$date, abs_ret = abs(nk$ret),     series = "日経平均"),
  tibble(date = nk$date, abs_ret = abs(r_iid_nk),   series = "iid 正規 (シミュレーション)")
) |>
  mutate(series = fct_inorder(series)) |>
  ggplot(aes(date, abs_ret)) +
  geom_line(linewidth = 0.2) +
  facet_wrap(~ series, ncol = 1) +
  labs(x = NULL, y = "|収益率| (%)", title = "変動の大きさの時系列")

# LN 第1章 図1.6 (fig-abs-long) と同じ: 絶対収益率の自己相関は非常に長く続く
plot_acf(abs(nk$ret), lag_max = 250, title = "日経平均の絶対収益率の ACF (ラグ 250 まで)")

## 3.5 期間を長くすると分布は正規に近づく (集計正規性) ----
# LN 第1章 表1.3 (tbl-aggregation) と同じ: 日次の対数収益率を週・月ごとに足す
# (対数収益率は足し算できる. 週の区切りは floor_date の既定 = 日曜始まり)
nk_w <- nk |>
  mutate(week = floor_date(date, "week")) |>
  group_by(week) |> summarise(ret = sum(ret))
nk_m <- nk |>
  mutate(month = floor_date(date, "month")) |>
  group_by(month) |> summarise(ret = sum(ret))
bind_rows(
  summary_stats(nk$ret)   |> mutate(freq = "日次"),
  summary_stats(nk_w$ret) |> mutate(freq = "週次"),
  summary_stats(nk_m$ret) |> mutate(freq = "月次")
) |> relocate(freq)
# 尖度は 日次 > 週次 > 月次 の順に小さくなり, 3 に近づく.

## 3.6 レバレッジ効果: 収益率とボラティリティの負の相関 ----
# LN 第1章 図1.7 (fig-leverage) と同じ
# 今日の収益率 r[t] と, k 日後の変動の大きさ |r[t+k]| の相関を, k を -10〜10 で見る
# (k = 0 は同じ日, k < 0 は過去の変動の大きさとの相関). lev_corr() は fts_utils.R で定義
bind_rows(
  lev_corr(nk$ret) |> mutate(series = "日経平均"),
  lev_corr(fx$ret) |> mutate(series = "ドル円")
) |>
  ggplot(aes(k, corr, colour = series)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_hline(yintercept = c(-1, 1) * 1.96 / sqrt(nrow(nk)),
             linetype = "dashed", colour = "steelblue") +   # 無相関のときの 95% の範囲
  geom_line() + geom_point() +
  scale_x_continuous(breaks = -10:10) +
  labs(x = "k (日)", y = "cor(r[t], |r[t+k]|)",
       title = "レバレッジ効果: 収益率と (その後の) 変動の大きさの相関", colour = NULL) +
  theme_fts()
# 日経平均: k >= 0 で負 (下落の後に変動が大きくなる), k < 0 では 0 の周り → 向きのある関係.
# ドル円: 同じ日 (k = 0) は負だが, その後は日経平均ほど続かない
#        (ドル円の下落 = 円高は, リスク回避の局面で起きやすい).

# 4. 自分で試す ----
# (1) 2. の sd_sim や n_sim を変えて, iid 正規の系列の見え方が変わるか確かめる.
# (2) 3. の期間を変える (例: 2008〜2009 年の金融危機, 2020 年のコロナ・ショック,
#     2013 年以降). 尖度やボラティリティ・クラスタリングの強さはどう変わるか.
# (3) 別の系列で同じ分析をする. 例:
#     oil <- load_fts_data("oil_daily")    # 原油 (WTI, Brent)
#     vix <- load_fts_data("vix_daily")    # VIX
# (4) 最新のデータを自分で取得して試す (インターネット接続が必要):
#     library(quantmod)
#     getSymbols("^N225", src = "yahoo", from = "2020-01-01")
#     getSymbols("DEXJPUS", src = "FRED")
