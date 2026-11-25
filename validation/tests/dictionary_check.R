library(here)
rm(list = ls())
source(here("config.R"))
source(here("lib/read_who_drug_idf.R"))

# Webツールが使う変換済み辞書(dictionary_data/meddra/<version>.js・who_drug/<version>.js)が、
# Boxの元データ(external_dict_dir配下のMedDRA .asc・WHO Drug/IDF)から正しく作られていることを確認する。
# 期待値はWebツールの変換処理(meddra_import.js・who_drug_import.js)を使わず、Rで元データから作る。
# dictionary_data/versions.jsに登録されている全バージョンが対象。NGがあればその時点で停止する。
# 辞書を作り直したとき(バージョン追加・変換処理の修正時)に実行する

dictionary_data_dir <- here("..", "dictionary_data")
meddra_source_parent_dir <- file.path(external_dict_dir, "MedDRA")

# 版ごとの行数の増減の許容範囲(1つ前の版からの変化率)
max_row_change_rate <- 0.10
# WHO Drugで一般名(generic_name_en)が空の行の割合の上限
max_who_drug_blank_generic_rate <- 0.20

ok <- function(...) cat(..., "\n", sep = "")
ng <- function(...) stop(str_c(...), call. = FALSE)

# 辞書の.jsファイル(「window.__X = ...;」の形式)から、代入されているJSONの部分だけを取り出して読む
read_dictionary_js <- function(path) {
  text <- read_file(path)
  json <- text %>%
    str_remove("^window\\.__\\w+ = window\\.__\\w+ \\|\\| \\{\\};\\n") %>%
    str_remove("^window\\.__\\w+\\[[^\\]]+\\] = ") %>%
    str_remove(";\\n?$")
  dict <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  rows <- map(dict$rows, ~ map_chr(.x, ~ if (is.null(.x)) NA_character_ else .x))
  tibble(!!!set_names(transpose(rows) %>% map(unlist), unlist(dict$columns)))
}

read_meddra_asc <- function(version_dir, filename) {
  read_delim(file.path(version_dir, filename), delim = "$", col_names = FALSE, col_types = cols(.default = "c"), quote = "", na = character(0))
}

# 元データ(.asc)から、LLTごとにPTと主SOC(mdhier.ascのprimary_soc_fg=Y)の経路を結合した期待値を作る
build_expected_meddra <- function(version_dir) {
  llt <- read_meddra_asc(version_dir, "llt.asc") %>% select(llt_code = X1, llt_name = X2, pt_code = X3)
  pt <- read_meddra_asc(version_dir, "pt.asc") %>% select(pt_code = X1, pt_name = X2)
  primary_path <- read_meddra_asc(version_dir, "mdhier.asc") %>%
    filter(X12 == "Y") %>%
    select(pt_code = X1, hlt_code = X2, hlgt_code = X3, soc_code = X4, hlt_name = X6, hlgt_name = X7, soc_name = X8)
  llt %>%
    left_join(pt, by = "pt_code") %>%
    left_join(primary_path, by = "pt_code") %>%
    select(llt_code, llt_name, pt_code, pt_name, hlt_code, hlt_name, hlgt_code, hlgt_name, soc_code, soc_name)
}

# actualとexpectedが(行の並び順を問わず)全行・全列で一致することを確認する
check_rows_identical <- function(actual, expected, label) {
  only_in_actual <- anti_join(actual, expected, by = names(expected))
  only_in_expected <- anti_join(expected, actual, by = names(expected))
  if (nrow(only_in_actual) > 0 || nrow(only_in_expected) > 0) {
    sample_row <- function(d) if (nrow(d) > 0) paste(unlist(d[1, ]), collapse = " | ") else "(なし)"
    ng(
      label, ": 元データとの全件一致チェック: NG(辞書のみ: ", nrow(only_in_actual), "行、元データのみ: ", nrow(only_in_expected), "行。",
      "辞書のみの例: ", sample_row(only_in_actual), " / 元データのみの例: ", sample_row(only_in_expected), ")"
    )
  }
  ok(label, ": 元データとの全件一致チェック: OK(", nrow(actual), "行が全列で一致)")
}

# rowsの行数が1つ前の版から±max_row_change_rateの範囲内であることを確認する(row_countsは古い順)
check_row_count_changes <- function(row_counts, kind) {
  if (length(row_counts) < 2) return(invisible(NULL))
  for (i in 2:length(row_counts)) {
    rate <- (row_counts[[i]] - row_counts[[i - 1]]) / row_counts[[i - 1]]
    label <- str_c(kind, " ", names(row_counts)[i])
    if (abs(rate) > max_row_change_rate) {
      ng(label, ": 行数の増減チェック: NG(", names(row_counts)[i - 1], "の", row_counts[[i - 1]], "行から", row_counts[[i]], "行(", sprintf("%+.1f%%", 100 * rate), ")。許容範囲は±", 100 * max_row_change_rate, "%)")
    }
    ok(label, ": 行数の増減チェック: OK(", names(row_counts)[i - 1], "から", sprintf("%+.1f%%", 100 * rate), ")")
  }
}

# versions.js
versions_text <- read_file(file.path(dictionary_data_dir, "versions.js"))
dictionary_versions <- versions_text %>%
  str_extract("(?s)window\\.__dictionaryVersions = (\\{.*\\});", group = 1) %>%
  jsonlite::fromJSON(simplifyVector = FALSE)
for (kind in c("meddra", "who_drug")) {
  registered_files <- map_chr(dictionary_versions[[kind]], "file")
  existing_files <- list.files(file.path(dictionary_data_dir, kind), pattern = "\\.js$") %>% str_remove("\\.js$")
  missing_files <- setdiff(registered_files, existing_files)
  unregistered_files <- setdiff(existing_files, registered_files)
  if (length(missing_files) > 0) ng("versions.js(", kind, "): 登録ファイル存在チェック: NG(ファイルが無い: ", paste(missing_files, collapse = ", "), ")")
  if (length(unregistered_files) > 0) ng("versions.js(", kind, "): 未登録ファイルチェック: NG(versions.jsに無い: ", paste(unregistered_files, collapse = ", "), ")")
  ok("versions.js(", kind, "): 登録とファイルの一致チェック: OK(", length(registered_files), "バージョン)")
}

# MedDRA
meddra_versions <- dictionary_versions$meddra
meddra_versions <- meddra_versions[order(numeric_version(map_chr(meddra_versions, "label")))]
meddra_row_counts <- c()
for (v in meddra_versions) {
  label <- str_c("MedDRA ", v$label)
  version_dir <- file.path(meddra_source_parent_dir, v$label)
  if (!dir.exists(version_dir)) ng(label, ": 元データ存在チェック: NG(", version_dir, "が無い)")
  actual <- read_dictionary_js(file.path(dictionary_data_dir, "meddra", str_c(v$file, ".js")))
  expected <- build_expected_meddra(version_dir)
  if (any(duplicated(actual$llt_code))) ng(label, ": LLT重複チェック: NG(", sum(duplicated(actual$llt_code)), "件のLLTコードが複数行ある)")
  code_cols <- c("llt_code", "pt_code", "hlt_code", "hlgt_code", "soc_code")
  bad_code <- actual %>% filter(if_any(all_of(code_cols), ~ is.na(.x) | !str_detect(.x, "^[0-9]{8}$")))
  if (nrow(bad_code) > 0) ng(label, ": コード形式チェック: NG(", nrow(bad_code), "行。例: ", paste(unlist(bad_code[1, ]), collapse = " | "), ")")
  name_cols <- c("llt_name", "pt_name", "hlt_name", "hlgt_name", "soc_name")
  blank_name <- actual %>% filter(if_any(all_of(name_cols), ~ is.na(.x) | .x == ""))
  if (nrow(blank_name) > 0) ng(label, ": 名称の空欄チェック: NG(", nrow(blank_name), "行。例: ", paste(unlist(blank_name[1, ]), collapse = " | "), ")")
  ok(label, ": LLT重複・コード形式・名称の空欄チェック: OK(", nrow(actual), "行)")
  check_rows_identical(actual, expected, label)
  meddra_row_counts[v$label] <- nrow(actual)
}
check_row_count_changes(meddra_row_counts, "MedDRA")

# WHO Drug
# バージョン名(例: "2025 Sep 1")を年・月で古い順に並べる(月名はロケールに依存しないよう英語の略称で照合する)
who_drug_versions <- dictionary_versions$who_drug
who_drug_order <- map_chr(who_drug_versions, function(v) {
  parts <- str_match(v$label, "^([0-9]{4}) ([A-Za-z]{3}) ([0-9]{1,2})$")
  month <- match(parts[3], month.abb)
  if (is.na(month)) NA_character_ else sprintf("%s-%02d-%02d", parts[2], month, as.integer(parts[4]))
})
if (any(is.na(who_drug_order))) ng("WHO Drug: バージョン名の形式チェック: NG(「年 月 日」形式でないバージョンがある)")
who_drug_versions <- who_drug_versions[order(who_drug_order)]
who_drug_row_counts <- c()
for (v in who_drug_versions) {
  label <- str_c("WHO Drug ", v$label)
  version_dir <- file.path(who_drug_idf_parent_dir, v$label)
  # build_who_drug_idf()は元データが無いと変換済み.jsを読むため、比較の前に元データがあることを確認する
  if (!dir.exists(file.path(version_dir, "WHODD")) || !dir.exists(file.path(version_dir, "IDF"))) {
    ng(label, ": 元データ存在チェック: NG(", version_dir, "にWHODD・IDFフォルダが無い)")
  }
  actual <- read_dictionary_js(file.path(dictionary_data_dir, "who_drug", str_c(v$file, ".js")))
  expected <- suppressWarnings(build_who_drug_idf(who_drug_idf_parent_dir, v$label)) %>%
    distinct(drug_code, full_name_en, generic_name_en)
  blank_generic_rate <- mean(is.na(actual$generic_name_en))
  if (blank_generic_rate > max_who_drug_blank_generic_rate) {
    ng(label, ": 一般名の空欄率チェック: NG(", sprintf("%.1f%%", 100 * blank_generic_rate), "。上限は", 100 * max_who_drug_blank_generic_rate, "%)")
  }
  ok(label, ": 一般名の空欄率チェック: OK(", sprintf("%.1f%%", 100 * blank_generic_rate), ")")
  check_rows_identical(actual, expected, label)
  who_drug_row_counts[v$label] <- nrow(actual)
}
check_row_count_changes(who_drug_row_counts, "WHO Drug")
