# ===========================================
# 金融時系列解析 2026年度  コアデータの取得
# 11/01/2026
# ===========================================
# FRED, 財務省 (国債金利), 総務省統計局 (CPI), Yahoo! Finance から授業で使うコアデータを取得し,
# CSV (UTF-8, 列名は snake_case, 日付は YYYY-MM-DD) に保存する.
# 実行: Rscript _gen/fetch_core_data.R <出力フォルダ>
# 取得したデータは CSV に固定して配る (授業中は再取得しない).

# 0. 準備 ----
library(tidyverse)

args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) >= 1) args[1] else "class"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# FRED の系列を1本取得して tibble (date, value) で返す
get_fred <- function(id) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id)
  read_csv(url, show_col_types = FALSE, na = c("", ".", "NA")) |>
    rename(date = 1, value = 2) |>
    mutate(date = as.Date(date), value = as.numeric(value))
}

# 複数の FRED 系列を横に並べる (names(ids) が列名になる)
get_fred_wide <- function(ids) {
  imap(ids, \(id, nm) get_fred(id) |> rename(!!nm := value)) |>
    reduce(full_join, by = "date") |>
    arrange(date)
}

save_csv <- function(df, name) {
  path <- file.path(out_dir, paste0(name, ".csv"))
  write_csv(df, path, na = "")
  message(sprintf("%-28s %6d 行  %s 〜 %s", basename(path), nrow(df),
                  min(df$date), max(df$date)))
}

# 1. 日次データ (FRED) ----
# 日経平均 (終値). 休場日は FRED 側で欠測 → 行ごと除く
get_fred("NIKKEI225") |> drop_na() |> rename(close = value) |>
  save_csv("nikkei225_daily")

# ドル円 (NY 正午のレート, 1ドル=何円)
get_fred("DEXJPUS") |> drop_na() |> rename(usdjpy = value) |>
  save_csv("usdjpy_daily")

# 米国の金利 (3か月物・10年物国債利回り, %)
get_fred_wide(c(us3m = "DGS3MO", us10y = "DGS10")) |>
  filter(!(is.na(us3m) & is.na(us10y))) |>
  save_csv("us_rates_daily")

# 原油価格 (WTI, Brent, ドル/バレル)
get_fred_wide(c(wti = "DCOILWTICO", brent = "DCOILBRENTEU")) |>
  filter(!(is.na(wti) & is.na(brent))) |>
  save_csv("oil_daily")

# VIX (S&P500 のインプライド・ボラティリティ指数)
get_fred("VIXCLS") |> drop_na() |> rename(vix = value) |>
  save_csv("vix_daily")

# 2. 日本国債の金利 (財務省, 日次) ----
# 和暦の日付 (例: S49.9.24, H31.4.26, R1.5.7) を西暦に直す
wareki_to_date <- function(x) {
  era  <- substr(x, 1, 1)
  rest <- str_split_fixed(substr(x, 2, nchar(x)), "\\.", 3)
  base <- c(M = 1867, T = 1911, S = 1925, H = 1988, R = 2018)[era]
  make_date(base + as.integer(rest[, 1]), as.integer(rest[, 2]), as.integer(rest[, 3]))
}

read_mof <- function(url) {
  tmp <- tempfile(fileext = ".csv")
  download.file(url, tmp, quiet = TRUE, mode = "wb")
  read_csv(tmp, skip = 1, locale = locale(encoding = "CP932"),
           col_types = cols(.default = "c"), show_col_types = FALSE) |>
    rename(wareki = 1) |>
    filter(str_detect(wareki, "^[MTSHR][0-9]+\\.[0-9]+\\.[0-9]+$"))
}

jgb <- bind_rows(
  read_mof("https://www.mof.go.jp/jgbs/reference/interest_rate/data/jgbcm_all.csv"),
  read_mof("https://www.mof.go.jp/jgbs/reference/interest_rate/jgbcm.csv")
) |>
  mutate(date = wareki_to_date(wareki)) |>
  distinct(date, .keep_all = TRUE) |>
  select(date, jgb1y = `1年`, jgb2y = `2年`, jgb5y = `5年`, jgb10y = `10年`,
         jgb20y = `20年`, jgb30y = `30年`) |>
  mutate(across(-date, \(v) suppressWarnings(as.numeric(v)))) |>
  arrange(date)
save_csv(jgb, "jgb_yields_daily")

# 3. 月次データ (FRED) ----
# 日本: コールレート (無担保・翌日物), 10年国債利回り, 失業率 (季調済),
#       鉱工業生産 (製造業, 前年同月比 %)
get_fred_wide(c(call_rate = "IRSTCI01JPM156N", jgb10y = "IRLTLT01JPM156N",
                unemp = "LRUNTTTTJPM156S", ip_yoy = "JPNPRMNTO01GYSAM")) |>
  filter(date >= as.Date("1985-01-01")) |>
  save_csv("jp_macro_monthly")

# 米国: 消費者物価 (季調前), 鉱工業生産 (季調済), 失業率 (季調済), 小売売上高 (季調前)
# 季調前の系列は, トレンド・季節性・SARIMA の回で使う
get_fred_wide(c(cpi_nsa = "CPIAUCNS", indpro = "INDPRO", unrate = "UNRATE",
                retail_nsa = "RSXFSN")) |>
  filter(date >= as.Date("1960-01-01")) |>
  save_csv("us_macro_monthly")

# 4. 日本の消費者物価指数 (月次, 総合, 季調前) ----
# 2020年以降: 総務省統計局 (2020年基準, zmi2020aa.csv).
# 2019年以前: FRED (OECD 系列 JPNCPIALLMINMEI, 2015年基準) を, 2020-01〜2021-06 の重なりで
# 2020年基準に換算してつなぐ.
tmp <- tempfile(fileext = ".csv")
download.file("https://www.stat.go.jp/data/cpi/2020/csv/zmi2020aa.csv", tmp,
              quiet = TRUE, mode = "wb")
cpi_new <- read_csv(tmp, col_names = FALSE, col_types = cols(.default = "c"),
                    locale = locale(encoding = "CP932"), show_col_types = FALSE) |>
  select(ym = 1, cpi = 2) |>
  filter(str_detect(ym, "^[0-9]{6}$")) |>
  mutate(date = make_date(as.integer(substr(ym, 1, 4)), as.integer(substr(ym, 5, 6)), 1),
         cpi = as.numeric(cpi)) |>
  select(date, cpi)
cpi_old <- get_fred("JPNCPIALLMINMEI") |> rename(cpi_old = value)
ratio <- inner_join(cpi_new, cpi_old, by = "date") |>
  summarise(r = mean(cpi / cpi_old)) |> pull(r)
jp_cpi <- bind_rows(
  cpi_old |> filter(date < min(cpi_new$date)) |>
    transmute(date, cpi = round(cpi_old * ratio, 3), source = "FRED (OECD), 2020年基準に換算"),
  cpi_new |> mutate(source = "総務省統計局 (2020年基準)")
) |> arrange(date)
save_csv(jp_cpi, "jp_cpi_monthly")

# 5. 株価 (Yahoo! Finance, quantmod) ----
library(quantmod)
get_yahoo <- function(symbol, from, periodicity = "daily") {
  x <- getSymbols(symbol, src = "yahoo", from = from, auto.assign = FALSE)
  d <- tibble(date = as.Date(index(x)), value = as.numeric(Ad(x)))  # 調整後終値
  if (periodicity == "monthly") {
    # 月次は日次データから作る (各月の最後の取引日の値. date は月初の日付で表す).
    # Yahoo! の月次足は指数によって日付の付け方がずれるため使わない. 当月 (未確定) は除く.
    d <- d |>
      drop_na() |>
      mutate(date = floor_date(date, "month")) |>
      group_by(date) |> slice_tail(n = 1) |> ungroup() |>
      filter(date < floor_date(Sys.Date(), "month"))
  }
  d
}
get_yahoo_wide <- function(symbols, from, periodicity = "daily") {
  imap(symbols, \(s, nm) get_yahoo(s, from, periodicity) |> rename(!!nm := value)) |>
    reduce(full_join, by = "date") |>
    arrange(date)
}

# 日本の個別株 (日次, 調整後終値, 円). 市場の代理変数には日経平均 (nikkei225_daily) を使う.
# (TOPIX 連動 ETF 1306 は Yahoo! の分割調整に誤りがあるため使わない. 2026-11-01 確認)
#   mufg: 三菱UFJ FG (8306), smfg: 三井住友 FG (8316), mizuho: みずほ FG (8411),
#   toyota: トヨタ自動車 (7203), honda: 本田技研工業 (7267),
#   sbg: ソフトバンクグループ (9984)
get_yahoo_wide(c(mufg = "8306.T", smfg = "8316.T", mizuho = "8411.T",
                 toyota = "7203.T", honda = "7267.T", sbg = "9984.T"), from = "2005-01-01") |>
  save_csv("jp_stocks_daily")

# 日米英の株価指数 (月次, 月末値. date は各月の月初の日付で表す)
get_yahoo_wide(c(nikkei225 = "^N225", sp500 = "^GSPC", ftse100 = "^FTSE"),
               from = "1990-01-01", periodicity = "monthly") |>
  drop_na() |>                         # 3指数がそろう月だけ残す
  save_csv("intl_indices_monthly")

message("取得日: ", Sys.Date())
