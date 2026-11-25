# ===========================================
# 金融時系列解析 2026年度  パッケージの一括インストール
# 11/26/2026
# ===========================================
# 授業の R 演習で使うパッケージを, まだ入っていないものだけインストールし,
# すべて読み込めるかを確かめる. 初回の授業の前に一度実行する (数分〜10分程度かかる).

# 0. R のバージョンの確認 ----
# 演習スクリプトでは R 4.1 以降の書き方 (|> と \(x)) を使う
if (getRversion() < "4.1.0") {
  stop("R のバージョンが古すぎます (", getRversion(), "). R 4.1 以上をインストールしてください.")
}
cat("R のバージョン:", as.character(getRversion()), "\n")

# 1. 使うパッケージ ----
pkgs <- c(
  # データの扱い・作図
  "tidyverse", "patchwork", "zoo", "xts", "quantmod",
  # 第1〜3日: ARMA, 分解, ARIMA, 単位根, 時系列回帰
  "forecast", "TSA", "urca", "tseries", "lmtest", "sandwich", "dynlm", "exuber",
  # 第4日: GARCH, 長期記憶, レジーム・スイッチング
  "rugarch", "fGarch", "FinTS", "fracdiff", "arfima", "MSwM",
  # 第5〜6日: VAR, 共和分・誤差修正モデル, 多変量 GARCH
  "vars", "ARDL", "rmgarch",
  # 第7日: 状態空間モデル
  "dlm", "KFAS",
  # 付録: 高頻度データ
  "highfrequency"
)

# 2. 未インストールのものだけ入れる ----
installed <- rownames(installed.packages())
to_install <- setdiff(pkgs, installed)
if (length(to_install) > 0) {
  cat("インストールするパッケージ:", paste(to_install, collapse = ", "), "\n")
  install.packages(to_install, repos = "https://cloud.r-project.org")
} else {
  cat("すべてインストール済みです.\n")
}

# 3. 読み込めるかを確かめる ----
ok <- vapply(pkgs, \(p) requireNamespace(p, quietly = TRUE), logical(1))
print(data.frame(package = pkgs, ok = ok), row.names = FALSE)
if (all(ok)) {
  cat("\nすべてのパッケージが使えます.\n")
} else {
  cat("\n読み込めないパッケージ:", paste(pkgs[!ok], collapse = ", "),
      "\nエラーメッセージを控えて, 授業の前に相談してください.\n")
}
