library(here)
rm(list = ls())
source(here("config.R"))

# check_value_equals(固定値チェック)用のCSV設定ファイルのパス。内容(チェックしたい固定値)は
# 試験ごとに異なるため、ここで指定する。リポジトリ外の任意の場所でよい
fixed_value_checks_csv_path <- file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/fixed_value_checks_test8.csv")

# Webツールの「ZIPで一括ダウンロード」(dummy_data.zip)を、ダウンロードフォルダに展開したフォルダ
other_domains_web_csv_dir <- fs::path_home("Downloads", "dummy_data")
dm_web_csv_path <- file.path(other_domains_web_csv_dir, "DM_dummy.csv")
ae_web_csv_path <- file.path(other_domains_web_csv_dir, "AE_dummy.csv")
ds_web_csv_path <- file.path(other_domains_web_csv_dir, "DS_dummy.csv")

# このファイル固定のjson_path
json_path <- file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/json/fortest8_261112_1157.json")
source(here("lib/validate_common.R"))

# Web版CSVとの整合性チェック(json_pathの設定間違いの検知)用のSTUDYID期待値。
# STUDYID文字列をここに直接書きたくないため、Web版(main.js)と同じくEDC仕様JSONのname(試験名)+"_dummy"から作る
expected_studyid <- str_c(jsonlite::read_json(json_path)[["name"]], "_dummy")

# 被験者データ(ae/dm/ds/other_domains)をWebツールが生成したCSVから読み込む
dm <- read_csv(dm_web_csv_path, col_types = cols(.default = "c"), na = character(0))
ae <- read_csv(ae_web_csv_path, col_types = cols(.default = "c"), na = character(0))
ds <- read_csv(ds_web_csv_path, col_types = cols(.default = "c"), na = character(0))
other_domains <- load_csv_datasets(other_domains_web_csv_dir)
# load_csv_datasets()はファイル名から拡張子を除いた名前をそのままキーにするため、
# Webツールの出力ファイル名(例: CE_dummy.csv)の"_dummy"サフィックスを外してprefix名に揃える
names(other_domains) <- str_remove(names(other_domains), "_dummy$")
# facilities(施設一覧、code/ja/en列。SDTMドメインではないためother_domainsバリデーションの対象外にする)は
# DM.SITEIDとの整合性チェック用に別途取り出しておく
facilities <- other_domains[["facilities"]]
other_domains <- other_domains[setdiff(names(other_domains), c("DM", "AE", "DS", "facilities"))]

# json_pathの設定間違い(意図しない試験のJSONを指している)を、CSVの中身からも検知できるよう、
# 全ドメインのSTUDYIDがjson_pathのEDC仕様JSONから作った期待値と一致することを確認する
dm %>% check_studyid_matches(expected_studyid, domain_name = "DM")
ae %>% check_studyid_matches(expected_studyid, domain_name = "AE")
ds %>% check_studyid_matches(expected_studyid, domain_name = "DS")
for (prefix in names(other_domains)) {
  other_domains[[prefix]] %>% check_studyid_matches(expected_studyid, domain_name = prefix)
}

registration_n <- nrow(dm)
# discontinuation_dateは被験者ごとの中止日という「その乱数シードでの生成結果」に依存する値のため、
# Web版自身のdsから作る
discontinuation_date <- build_discontinuation_date_table(ds)

# 比較に不要な中間オブジェクトが環境に残らないよう、それら以外は削除する
# (source()より前に行うこと。後だと読み込んだ関数まで削除されてしまう)
rm(list = setdiff(ls(), c("ae", "dm", "ds", "other_domains", "facilities", "registration_n", "json_path", "discontinuation_date", "fixed_value_checks_csv_path")))

source(here("lib/validate_common.R"))

# DMのSITEIDが、facilities_dummy.csv(施設一覧)のcode列に含まれる値であることを確認する
dm %>% check_values_subset_of("SITEID", facilities[["code"]], domain_name = "DM/facilities")

names(other_domains) <- tolower(names(other_domains))

# グローバル環境に一括展開
list2env(other_domains, envir = .GlobalEnv)

# test8個別チェック
# ここにドメインごとのチェックを追加していく(参考: tests/test1.R〜test7.R)
# data(domainドメイン)のtarget列(suffix付き)が、fixed_value_checks_csv_pathの期待値と一致することを確認する
run_target_value_checks <- function(data, domain) {
  str_c(target, suffix) %>% walk(~ run_value_equals_checks_from_csv(data, domain, .x, fixed_value_checks_csv_path))
}

# DM
c("RFICDTC", "BRTHDTC", "SEX", "RACE", "COUNTRY") %>% check_required_vars(dm, ., domain_name = "DM")
dm %>% check_date_before_today("BRTHDTC", domain_name = "DM")
dm %>% check_date_after_var_before_today("RFICDTC", "BRTHDTC", domain_name = "DM")
c("SEX", "RACE", "COUNTRY") %>% walk(~ run_value_equals_checks_from_csv(dm, "DM", .x, fixed_value_checks_csv_path))

# 実データ(rawdata)のDM。生成データ(dm)との比較用
raw_dm <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/DM.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# dmとraw_dmの列名が(並び順を問わず)一致することを確認する
only_in_dm <- setdiff(names(dm), names(raw_dm))
only_in_raw_dm <- setdiff(names(raw_dm), names(dm))
if (length(only_in_dm) > 0 || length(only_in_raw_dm) > 0) {
  stop(str_c(
    "DM: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_dm) > 0) paste(only_in_dm, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_dm) > 0) paste(only_in_raw_dm, collapse = ", ") else "(なし)", ")"
  ))
}
cat("DM: 列名一致チェック: OK(", length(names(dm)), "列が並び順を除いて一致)\n", sep = "")

# IE(ie_100)
# IETESTCDごとに、IETEST/IECAT/IEORRES/VISIT/VISITNUM(suffix付き)が固定値と一致することを確認する
# (IEORRESの選択肢は選択基準がNのみ、除外基準がYのみ)。
# IEORRESは必須ではない(空欄の行は出力されない)。IEDTC(確認日)はIEORRESが入っている行だけ必須
# (validate_presence_if: ORRES.present?)・今日以前、IEORRESが空の行は空欄であることを確認する
run_ie_testcd_checks <- function(ie, ietestcd, suffix, fixed_value_checks_csv_path) {
  target_ie <- c("IETEST", "IECAT", "IEORRES", "VISIT", "VISITNUM")
  label <- str_c("IE(", ietestcd, ")")
  tmp_ie <- ie %>% filter(IESPID == "ie_100" & IETESTCD == ietestcd)
  tmp_ie %>% check_not_empty("レコード有無チェック", domain_name = label)
  orres_var <- str_c("IEORRES", suffix)
  tmp_ie <- tmp_ie %>% rename_with(~ str_c(.x, suffix), all_of(target_ie))
  str_c(target_ie, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_ie, "IE", .x, fixed_value_checks_csv_path))
  tmp_ie_done <- tmp_ie %>% filter(.data[[orres_var]] != "")
  tmp_ie_done %>% check_required_vars("IEDTC", domain_name = label)
  tmp_ie_done %>% check_date_before_today("IEDTC", domain_name = label)
  tmp_ie %>% filter(.data[[orres_var]] == "") %>% check_blank_vars("IEDTC", domain_name = label)
}

ie %>% run_ie_testcd_checks("IN01", "_1", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("IN02", "_2", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("IN03", "_3", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("IN04", "_4", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("IN05", "_5", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("IN06", "_6", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("IN07", "_7", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("IN08", "_8", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX01", "_9", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX02", "_10", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX03", "_11", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX04", "_12", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX05", "_13", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX06", "_14", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX07", "_15", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX08", "_16", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX09", "_17", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX10", "_18", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX11", "_19", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX12", "_20", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EX13", "_21", fixed_value_checks_csv_path)

# IN02のIEORRESは、同意取得日時点の年齢が18歳未満または65歳以上の被験者だけ必須
# (validate_presence_if: age(ref('registration',1), ref('registration',2)) <18 || ...>=65)
dm %>%
  mutate(
    age = as.integer(time_length(interval(ymd(BRTHDTC), ymd(RFICDTC)), "years") %/% 1)
  ) %>%
  filter(age < 18 | age >= 65) %>%
  select(USUBJID) %>%
  left_join(ie %>% filter(IESPID == "ie_100" & IETESTCD == "IN02") %>% select(USUBJID, IEORRES), by = "USUBJID") %>%
  mutate(IEORRES = coalesce(IEORRES, "")) %>%
  check_required_vars("IEORRES", domain_name = "IE(IN02/18歳未満または65歳以上)")

# 実データ(rawdata)のIE。生成データ(ie)との比較用
raw_ie <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/IE.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# ieとraw_ieの列名が(並び順を問わず)一致することを確認する
only_in_ie <- setdiff(names(ie), names(raw_ie))
only_in_raw_ie <- setdiff(names(raw_ie), names(ie))
if (length(only_in_ie) > 0 || length(only_in_raw_ie) > 0) {
  stop(str_c(
    "IE: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_ie) > 0) paste(only_in_ie, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_ie) > 0) paste(only_in_raw_ie, collapse = ", ") else "(なし)", ")"
  ))
}
cat("IE: 列名一致チェック: OK(", length(names(ie)), "列が並び順を除いて一致)\n", sep = "")

# MH(screening_100)
# 1被験者につき、原疾患(WHO分類)のレコード(MHPRESPが空欄)と初発診断のレコード(MHPRESP=Y)が1件ずつ出力される
mh_meddra_vars <- c(
  "MHLLT", "MHLLTCD", "MHDECOD", "MHPTCD", "MHHLT", "MHHLTCD", "MHHLGT", "MHHLGTCD",
  "MHBODSYS", "MHBDSYCD", "MHSOC", "MHSOCCD"
)
tmp_mh <- mh %>% filter(MHSPID == "screening_100")
tmp_mh %>% check_not_empty("レコード有無チェック", domain_name = "MH(screening_100)")

suffix <- "_1"
target <- c("MHTERM", "MHCAT", "MHSCAT", "MHENRTPT", "MHENTPT", "VISIT", "VISITNUM")
label <- "MH(screening_100/原疾患)"
tmp_mh_1 <- tmp_mh %>% filter(MHPRESP == "")
tmp_mh_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_mh_1 %>%
  count(USUBJID, name = "record_count") %>%
  right_join(tmp_mh %>% distinct(USUBJID), by = "USUBJID") %>%
  mutate(record_count = coalesce(record_count, 0L)) %>%
  check_numeric_range("record_count", min_value = 1, max_value = 1, domain_name = label)
tmp_mh_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("MH")
tmp_mh_1 %>% check_required_vars("MHTERM", domain_name = label)
tmp_mh_1 %>% check_blank_vars(c("MHPRESP", "MHOCCUR", "MHSTDTC", mh_meddra_vars), domain_name = label)

suffix <- "_2"
target <- c("MHTERM", mh_meddra_vars, "MHCAT", "MHPRESP", "MHOCCUR", "VISIT", "VISITNUM")
label <- "MH(screening_100/初発診断)"
tmp_mh_2 <- tmp_mh %>% filter(MHPRESP == "Y")
tmp_mh_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_mh_2 %>%
  count(USUBJID, name = "record_count") %>%
  right_join(tmp_mh %>% distinct(USUBJID), by = "USUBJID") %>%
  mutate(record_count = coalesce(record_count, 0L)) %>%
  check_numeric_range("record_count", min_value = 1, max_value = 1, domain_name = label)
tmp_mh_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("MH")
tmp_mh_2 %>% check_required_vars("MHSTDTC", domain_name = label)
tmp_mh_2 %>% check_date_before_today("MHSTDTC", domain_name = label)
tmp_mh_2 %>% check_blank_vars(c("MHSCAT", "MHENRTPT", "MHENTPT"), domain_name = label)

# 実データ(rawdata)のMH。生成データ(mh)との比較用
raw_mh <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/MH.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# mhとraw_mhの列名が(並び順を問わず)一致することを確認する
only_in_mh <- setdiff(names(mh), names(raw_mh))
only_in_raw_mh <- setdiff(names(raw_mh), names(mh))
if (length(only_in_mh) > 0 || length(only_in_raw_mh) > 0) {
  stop(str_c(
    "MH: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_mh) > 0) paste(only_in_mh, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_mh) > 0) paste(only_in_raw_mh, collapse = ", ") else "(なし)", ")"
  ))
}
cat("MH: 列名一致チェック: OK(", length(names(mh)), "列が並び順を除いて一致)\n", sep = "")

add_mh_group <- function(data) {
  data %>%
    mutate(MHGROUP = str_c(MHSPID, "/", if_else(MHPRESP == "Y", "初発診断", "原疾患")), .before = 1)
}
summarise_value_pattern <- function(data) {
  data %>%
    pivot_longer(-MHGROUP, names_to = "variable", values_to = "value") %>%
    group_by(MHGROUP, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
mh_grouped <- add_mh_group(mh)
raw_mh_grouped <- add_mh_group(raw_mh)
mh_value_pattern <- full_join(
  summarise_value_pattern(mh_grouped), summarise_value_pattern(raw_mh_grouped),
  by = c("MHGROUP", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_mh))) %>%
  arrange(MHGROUP, variable)
mh_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("MH(", MHGROUP, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# MHSPID・ブロックごとに、各列が全空欄かどうかが生成データと実データで一致することを確認する
mh_common_groups <- intersect(mh_grouped$MHGROUP, raw_mh_grouped$MHGROUP)
mh_blank_pattern_ng <- mh_value_pattern %>%
  filter(MHGROUP %in% mh_common_groups) %>%
  filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
if (nrow(mh_blank_pattern_ng) > 0) {
  stop(str_c(
    "MH: 空欄パターン一致チェック: NG(",
    paste(str_c(mh_blank_pattern_ng$MHGROUP, "/", mh_blank_pattern_ng$variable, ": 生成=", mh_blank_pattern_ng$pattern_生成, "・実=", mh_blank_pattern_ng$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("MH: 空欄パターン一致チェック: OK(", paste(mh_common_groups, collapse = ", "), ")\n", sep = "")

# 実データ(rawdata)のRS。生成データ(rs)との比較用
raw_rs <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/RS.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# rsとraw_rsの列名が(並び順を問わず)一致することを確認する
only_in_rs <- setdiff(names(rs), names(raw_rs))
only_in_raw_rs <- setdiff(names(raw_rs), names(rs))
if (length(only_in_rs) > 0 || length(only_in_raw_rs) > 0) {
  stop(str_c(
    "RS: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_rs) > 0) paste(only_in_rs, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_rs) > 0) paste(only_in_raw_rs, collapse = ", ") else "(なし)", ")"
  ))
}
cat("RS: 列名一致チェック: OK(", length(names(rs)), "列が並び順を除いて一致)\n", sep = "")

# VISITNUM=100(screening_100)・400(evaluation1_400)・600(evaluation1_600)・900(evaluation1_900)のレコードについて、VISITNUM・RSTESTCDごとに各列の値の入り方
# (全空欄/一部空欄/値あり)と値の種類を生成データ・実データで並べて表示する
rs_compare_visitnums <- c("100", "400", "600", "900")
summarise_rs_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM %in% rs_compare_visitnums) %>%
    pivot_longer(-c(VISITNUM, RSTESTCD), names_to = "variable", values_to = "value") %>%
    group_by(VISITNUM, RSTESTCD, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
rs_value_pattern <- full_join(
  summarise_rs_value_pattern(rs), summarise_rs_value_pattern(raw_rs),
  by = c("VISITNUM", "RSTESTCD", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_rs))) %>%
  arrange(as.numeric(VISITNUM), RSTESTCD, variable)
rs_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("RS(VISITNUM=", VISITNUM, "/", RSTESTCD, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUMごとに、RSTESTCDごとに各列が全空欄かどうかが生成データと実データで一致することを確認する
for (visitnum in rs_compare_visitnums) {
  rs_common_testcds <- intersect(
    rs %>% filter(VISITNUM == visitnum) %>% pull(RSTESTCD),
    raw_rs %>% filter(VISITNUM == visitnum) %>% pull(RSTESTCD)
  )
  rs_blank_pattern_ng <- rs_value_pattern %>%
    filter(VISITNUM == visitnum & RSTESTCD %in% rs_common_testcds) %>%
    filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
  if (nrow(rs_blank_pattern_ng) > 0) {
    stop(str_c(
      "RS(VISITNUM=", visitnum, "): 空欄パターン一致チェック: NG(",
      paste(str_c(rs_blank_pattern_ng$RSTESTCD, "/", rs_blank_pattern_ng$variable, ": 生成=", rs_blank_pattern_ng$pattern_生成, "・実=", rs_blank_pattern_ng$pattern_実), collapse = ", "),
      ")"
    ))
  }
  cat("RS(VISITNUM=", visitnum, "): 空欄パターン一致チェック: OK(", paste(unique(rs_common_testcds), collapse = ", "), ")\n", sep = "")
}

# 実データ(rawdata)のCM。生成データ(cm)との比較用
raw_cm <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/CM.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# cmとraw_cmの列名が(並び順を問わず)一致することを確認する
only_in_cm <- setdiff(names(cm), names(raw_cm))
only_in_raw_cm <- setdiff(names(raw_cm), names(cm))
if (length(only_in_cm) > 0 || length(only_in_raw_cm) > 0) {
  stop(str_c(
    "CM: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_cm) > 0) paste(only_in_cm, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_cm) > 0) paste(only_in_raw_cm, collapse = ", ") else "(なし)", ")"
  ))
}
cat("CM: 列名一致チェック: OK(", length(names(cm)), "列が並び順を除いて一致)\n", sep = "")

# MedDRAのコーディング列(LLT〜SOC)を持つドメインごとに、MedDRAコードが入っているレコードを無作為に1件選び、
# TERM〜SOCの各変数がMedDRA辞書(元データの.asc)から引いた値と一致することを確認する
c(list(AE = ae), other_domains) %>% check_meddra_hierarchy_random(meddra_version = "29.1")

# CMDECODが、CMTRTの入力欄の種類(drug型の固定コード・自由入力、ラジオボタン等)に応じて
# 一般名が入っている、または空欄であることを確認する
cm %>% check_cmdecod_by_field_type(json_path, who_drug_version = "2026 Sep 1")

# VISITNUM=100(screening_100)・200(induction1_200)・300(induction2_300)・500(induction3_500)・700(hsct_700)・800(consoli1_800)のレコードについて、VISITNUM・CMTRTごとに各列の値の入り方
# (全空欄/一部空欄/値あり)と値の種類を生成データ・実データで並べて表示する
cm_compare_visitnums <- c("100", "200", "300", "500", "700", "800")
summarise_cm_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM %in% cm_compare_visitnums) %>%
    pivot_longer(-c(VISITNUM, CMTRT), names_to = "variable", values_to = "value") %>%
    group_by(VISITNUM, CMTRT, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
cm_value_pattern <- full_join(
  summarise_cm_value_pattern(cm), summarise_cm_value_pattern(raw_cm),
  by = c("VISITNUM", "CMTRT", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_cm))) %>%
  arrange(as.numeric(VISITNUM), CMTRT, variable)
cm_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("CM(VISITNUM=", VISITNUM, "/", CMTRT, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUMごとに、CMTRTごとに各列が全空欄かどうかが生成データと実データで一致することを確認する
for (visitnum in cm_compare_visitnums) {
  cm_common_trts <- intersect(
    cm %>% filter(VISITNUM == visitnum) %>% pull(CMTRT),
    raw_cm %>% filter(VISITNUM == visitnum) %>% pull(CMTRT)
  )
  cm_blank_pattern_ng <- cm_value_pattern %>%
    filter(VISITNUM == visitnum & CMTRT %in% cm_common_trts) %>%
    filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
  if (nrow(cm_blank_pattern_ng) > 0) {
    stop(str_c(
      "CM(VISITNUM=", visitnum, "): 空欄パターン一致チェック: NG(",
      paste(str_c(cm_blank_pattern_ng$CMTRT, "/", cm_blank_pattern_ng$variable, ": 生成=", cm_blank_pattern_ng$pattern_生成, "・実=", cm_blank_pattern_ng$pattern_実), collapse = ", "),
      ")"
    ))
  }
  cat("CM(VISITNUM=", visitnum, "): 空欄パターン一致チェック: OK(", paste(unique(cm_common_trts), collapse = ", "), ")\n", sep = "")
}

# LB
# LBの定義(screening_100の入力欄・CDISC設定)はtest4と同一のため、個別のチェックはtest4で行い、ここでは実データとの比較のみ行う
# 実データ(rawdata)のLB。生成データ(lb)との比較用
raw_lb <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/LB.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# lbとraw_lbの列名が(並び順を問わず)一致することを確認する
only_in_lb <- setdiff(names(lb), names(raw_lb))
only_in_raw_lb <- setdiff(names(raw_lb), names(lb))
if (length(only_in_lb) > 0 || length(only_in_raw_lb) > 0) {
  stop(str_c(
    "LB: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_lb) > 0) paste(only_in_lb, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_lb) > 0) paste(only_in_raw_lb, collapse = ", ") else "(なし)", ")"
  ))
}
cat("LB: 列名一致チェック: OK(", length(names(lb)), "列が並び順を除いて一致)\n", sep = "")

# VISITNUM=100(Screening)のレコードについて、LBTESTCDごとに各列の値の入り方(全空欄/一部空欄/値あり)と
# 値の種類を生成データ・実データで並べて表示する
summarise_lb_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM == "100") %>%
    pivot_longer(-LBTESTCD, names_to = "variable", values_to = "value") %>%
    group_by(LBTESTCD, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
lb_value_pattern <- full_join(
  summarise_lb_value_pattern(lb), summarise_lb_value_pattern(raw_lb),
  by = c("LBTESTCD", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_lb))) %>%
  arrange(LBTESTCD, variable)
lb_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("LB(VISITNUM=100/", LBTESTCD, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUM=100のレコードについて、LBTESTCDごとに、実データに値がある列が生成データで全空欄になっていないことを確認する
# (生成データは未実施(LBSTAT=NOT DONE)等の任意項目にも値が入るため、生成データのみ値がある場合はNGにしない)
lb_common_testcds <- intersect(
  lb %>% filter(VISITNUM == "100") %>% pull(LBTESTCD),
  raw_lb %>% filter(VISITNUM == "100") %>% pull(LBTESTCD)
)
lb_blank_pattern_ng <- lb_value_pattern %>%
  filter(LBTESTCD %in% lb_common_testcds) %>%
  filter(pattern_生成 == "全空欄" & pattern_実 != "全空欄")
if (nrow(lb_blank_pattern_ng) > 0) {
  stop(str_c(
    "LB(VISITNUM=100): 空欄パターン一致チェック: NG(",
    paste(str_c(lb_blank_pattern_ng$LBTESTCD, "/", lb_blank_pattern_ng$variable, ": 生成=", lb_blank_pattern_ng$pattern_生成, "・実=", lb_blank_pattern_ng$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("LB(VISITNUM=100): 空欄パターン一致チェック: OK(", paste(unique(lb_common_testcds), collapse = ", "), ")\n", sep = "")

# LB(screening_100)で、STATがNOT DONEでない行に結果・検査日が入っていることを確認する
# JSONの必須条件: 結果(LBORRES)はSTATが空欄なら必須(FL3TKDSRはFLT3-TKDが陽性の場合のみ)、検査日(LBDTC)は結果があれば必須
# (NPM1MUTは試料種別(LBSPEC)もSTATが空欄なら必須)
lb_flt3_tkd_positive_usubjid <- lb %>%
  filter(LBSPID == "screening_100" & LBTESTCD == "FLT3_TKD" & LBORRES == "POSITIVE") %>%
  pull(USUBJID)
for (lbtestcd in c("WBC", "BLASTLE", "MYBLALE", "NPM1MUT", "FL3ITDSR", "FL3TKDSR", "CYEXAM")) {
  tmp_lb_done <- lb %>% filter(LBSPID == "screening_100" & LBTESTCD == lbtestcd & LBSTAT != "NOT DONE")
  if (lbtestcd == "FL3TKDSR") tmp_lb_done <- tmp_lb_done %>% filter(USUBJID %in% lb_flt3_tkd_positive_usubjid)
  tmp_lb_done %>% check_required_vars(c("LBORRES", "LBDTC", if (lbtestcd == "NPM1MUT") "LBSPEC"), domain_name = str_c("LB(", lbtestcd, "/NOT DONE以外)"))
}

# VS
# 実データ(rawdata)のVS。生成データ(vs)との比較用
raw_vs <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/VS.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# vsとraw_vsの列名が(並び順を問わず)一致することを確認する
only_in_vs <- setdiff(names(vs), names(raw_vs))
only_in_raw_vs <- setdiff(names(raw_vs), names(vs))
if (length(only_in_vs) > 0 || length(only_in_raw_vs) > 0) {
  stop(str_c(
    "VS: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_vs) > 0) paste(only_in_vs, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_vs) > 0) paste(only_in_raw_vs, collapse = ", ") else "(なし)", ")"
  ))
}
cat("VS: 列名一致チェック: OK(", length(names(vs)), "列が並び順を除いて一致)\n", sep = "")

# VISITNUM=100(Screening)のレコードについて、VSTESTCDごとに各列の値の入り方(全空欄/一部空欄/値あり)と
# 値の種類を生成データ・実データで並べて表示する
summarise_vs_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM == "100") %>%
    pivot_longer(-VSTESTCD, names_to = "variable", values_to = "value") %>%
    group_by(VSTESTCD, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
vs_value_pattern <- full_join(
  summarise_vs_value_pattern(vs), summarise_vs_value_pattern(raw_vs),
  by = c("VSTESTCD", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_vs))) %>%
  arrange(VSTESTCD, variable)
vs_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("VS(VISITNUM=100/", VSTESTCD, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUM=100のレコードについて、VSTESTCDごとに、実データに値がある列が生成データで全空欄になっていないことを確認する
# (生成データは未実施(VSSTAT=NOT DONE)等の任意項目にも値が入るため、生成データのみ値がある場合はNGにしない)
vs_common_testcds <- intersect(
  vs %>% filter(VISITNUM == "100") %>% pull(VSTESTCD),
  raw_vs %>% filter(VISITNUM == "100") %>% pull(VSTESTCD)
)
vs_blank_pattern_ng <- vs_value_pattern %>%
  filter(VSTESTCD %in% vs_common_testcds) %>%
  filter(pattern_生成 == "全空欄" & pattern_実 != "全空欄")
if (nrow(vs_blank_pattern_ng) > 0) {
  stop(str_c(
    "VS(VISITNUM=100): 空欄パターン一致チェック: NG(",
    paste(str_c(vs_blank_pattern_ng$VSTESTCD, "/", vs_blank_pattern_ng$variable, ": 生成=", vs_blank_pattern_ng$pattern_生成, "・実=", vs_blank_pattern_ng$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("VS(VISITNUM=100): 空欄パターン一致チェック: OK(", paste(unique(vs_common_testcds), collapse = ", "), ")\n", sep = "")

# VS(screening_100)で、STATがNOT DONEでない行に結果・検査日が入っていることを確認する
# JSONの必須条件: 結果(VSORRES)はSTATが空欄なら必須、検査日(VSDTC)は結果があれば必須
for (vstestcd in c("HEIGHT", "WEIGHT")) {
  vs %>%
    filter(VSSPID == "screening_100" & VSTESTCD == vstestcd & VSSTAT != "NOT DONE") %>%
    check_required_vars(c("VSORRES", "VSDTC"), domain_name = str_c("VS(", vstestcd, "/NOT DONE以外)"))
}

# FA
# 実データ(rawdata)のFA。生成データ(fa)との比較用
raw_fa <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/FA.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# faとraw_faの列名が(並び順を問わず)一致することを確認する
only_in_fa <- setdiff(names(fa), names(raw_fa))
only_in_raw_fa <- setdiff(names(raw_fa), names(fa))
if (length(only_in_fa) > 0 || length(only_in_raw_fa) > 0) {
  stop(str_c(
    "FA: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_fa) > 0) paste(only_in_fa, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_fa) > 0) paste(only_in_raw_fa, collapse = ", ") else "(なし)", ")"
  ))
}
cat("FA: 列名一致チェック: OK(", length(names(fa)), "列が並び順を除いて一致)\n", sep = "")

# VISITNUM=100(screening_100)・200(induction1_200)・300(induction2_300)・500(induction3_500)・800(consoli1_800)のレコードについて、VISITNUM・FATESTCD・FAOBJごとに各列の値の入り方
# (全空欄/一部空欄/値あり)と値の種類を生成データ・実データで並べて表示する
fa_compare_visitnums <- c("100", "200", "300", "500", "800")
# 実データの例数が少なく、回答によって全空欄になる列があるVISITNUM。生成データのみ値がある場合はNGにしない
fa_generated_only_allowed_visitnums <- c("500", "800")
summarise_fa_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM %in% fa_compare_visitnums) %>%
    pivot_longer(-c(VISITNUM, FATESTCD, FAOBJ), names_to = "variable", values_to = "value") %>%
    group_by(VISITNUM, FATESTCD, FAOBJ, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
fa_value_pattern <- full_join(
  summarise_fa_value_pattern(fa), summarise_fa_value_pattern(raw_fa),
  by = c("VISITNUM", "FATESTCD", "FAOBJ", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_fa))) %>%
  arrange(as.numeric(VISITNUM), FATESTCD, FAOBJ, variable)
fa_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("FA(VISITNUM=", VISITNUM, "/", FATESTCD, "/", FAOBJ, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUMごとに、FATESTCD・FAOBJごとに各列が全空欄かどうかが生成データと実データで一致することを確認する
# (fa_generated_only_allowed_visitnumsのVISITNUMは、実データに値がある列が生成データで全空欄になっていないことだけを確認する)
for (visitnum in fa_compare_visitnums) {
  fa_common_keys <- intersect(
    fa %>% filter(VISITNUM == visitnum) %>% transmute(key = str_c(FATESTCD, "/", FAOBJ)) %>% pull(key),
    raw_fa %>% filter(VISITNUM == visitnum) %>% transmute(key = str_c(FATESTCD, "/", FAOBJ)) %>% pull(key)
  )
  fa_blank_pattern_ng <- fa_value_pattern %>%
    filter(VISITNUM == visitnum & str_c(FATESTCD, "/", FAOBJ) %in% fa_common_keys)
  if (visitnum %in% fa_generated_only_allowed_visitnums) {
    fa_blank_pattern_ng <- fa_blank_pattern_ng %>% filter(pattern_生成 == "全空欄" & pattern_実 != "全空欄")
  } else {
    fa_blank_pattern_ng <- fa_blank_pattern_ng %>% filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
  }
  if (nrow(fa_blank_pattern_ng) > 0) {
    stop(str_c(
      "FA(VISITNUM=", visitnum, "): 空欄パターン一致チェック: NG(",
      paste(str_c(fa_blank_pattern_ng$FATESTCD, "/", fa_blank_pattern_ng$FAOBJ, "/", fa_blank_pattern_ng$variable, ": 生成=", fa_blank_pattern_ng$pattern_生成, "・実=", fa_blank_pattern_ng$pattern_実), collapse = ", "),
      ")"
    ))
  }
  cat("FA(VISITNUM=", visitnum, "): 空欄パターン一致チェック: OK(", length(unique(fa_common_keys)), "項目)\n", sep = "")
}

# MI
# 実データ(rawdata)のMI。生成データ(mi)との比較用
raw_mi <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/MI.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# miとraw_miの列名が(並び順を問わず)一致することを確認する
only_in_mi <- setdiff(names(mi), names(raw_mi))
only_in_raw_mi <- setdiff(names(raw_mi), names(mi))
if (length(only_in_mi) > 0 || length(only_in_raw_mi) > 0) {
  stop(str_c(
    "MI: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_mi) > 0) paste(only_in_mi, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_mi) > 0) paste(only_in_raw_mi, collapse = ", ") else "(なし)", ")"
  ))
}
cat("MI: 列名一致チェック: OK(", length(names(mi)), "列が並び順を除いて一致)\n", sep = "")

# VISITNUM=100(Screening)のレコードについて、MITESTCDごとに各列の値の入り方(全空欄/一部空欄/値あり)と
# 値の種類を生成データ・実データで並べて表示する
summarise_mi_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM == "100") %>%
    pivot_longer(-MITESTCD, names_to = "variable", values_to = "value") %>%
    group_by(MITESTCD, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
mi_value_pattern <- full_join(
  summarise_mi_value_pattern(mi), summarise_mi_value_pattern(raw_mi),
  by = c("MITESTCD", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_mi))) %>%
  arrange(MITESTCD, variable)
mi_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("MI(VISITNUM=100/", MITESTCD, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUM=100のレコードについて、MITESTCDごとに各列が全空欄かどうかが生成データと実データで一致することを確認する
mi_common_testcds <- intersect(
  mi %>% filter(VISITNUM == "100") %>% pull(MITESTCD),
  raw_mi %>% filter(VISITNUM == "100") %>% pull(MITESTCD)
)
mi_blank_pattern_ng <- mi_value_pattern %>%
  filter(MITESTCD %in% mi_common_testcds) %>%
  filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
if (nrow(mi_blank_pattern_ng) > 0) {
  stop(str_c(
    "MI(VISITNUM=100): 空欄パターン一致チェック: NG(",
    paste(str_c(mi_blank_pattern_ng$MITESTCD, "/", mi_blank_pattern_ng$variable, ": 生成=", mi_blank_pattern_ng$pattern_生成, "・実=", mi_blank_pattern_ng$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("MI(VISITNUM=100): 空欄パターン一致チェック: OK(", paste(unique(mi_common_testcds), collapse = ", "), ")\n", sep = "")

# EC
# 実データ(rawdata)のEC。生成データ(ec)との比較用
raw_ec <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/EC.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# ecとraw_ecの列名が(並び順を問わず)一致することを確認する
only_in_ec <- setdiff(names(ec), names(raw_ec))
only_in_raw_ec <- setdiff(names(raw_ec), names(ec))
if (length(only_in_ec) > 0 || length(only_in_raw_ec) > 0) {
  stop(str_c(
    "EC: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_ec) > 0) paste(only_in_ec, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_ec) > 0) paste(only_in_raw_ec, collapse = ", ") else "(なし)", ")"
  ))
}
cat("EC: 列名一致チェック: OK(", length(names(ec)), "列が並び順を除いて一致)\n", sep = "")

# VISITNUM=300(induction2_300)・500(induction3_500)・800(consoli1_800)のレコードについて、VISITNUM・ECTRTごとに各列の値の入り方
# (全空欄/一部空欄/値あり)と値の種類を生成データ・実データで並べて表示する
ec_compare_visitnums <- c("300", "500", "800")
summarise_ec_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM %in% ec_compare_visitnums) %>%
    pivot_longer(-c(VISITNUM, ECTRT), names_to = "variable", values_to = "value") %>%
    group_by(VISITNUM, ECTRT, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
ec_value_pattern <- full_join(
  summarise_ec_value_pattern(ec), summarise_ec_value_pattern(raw_ec),
  by = c("VISITNUM", "ECTRT", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_ec))) %>%
  arrange(as.numeric(VISITNUM), ECTRT, variable)
ec_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("EC(VISITNUM=", VISITNUM, "/", ECTRT, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUMごとに、ECTRTごとに各列が全空欄かどうかが生成データと実データで一致することを確認する
for (visitnum in ec_compare_visitnums) {
  ec_common_trts <- intersect(
    ec %>% filter(VISITNUM == visitnum) %>% pull(ECTRT),
    raw_ec %>% filter(VISITNUM == visitnum) %>% pull(ECTRT)
  )
  ec_blank_pattern_ng <- ec_value_pattern %>%
    filter(VISITNUM == visitnum & ECTRT %in% ec_common_trts) %>%
    filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
  if (nrow(ec_blank_pattern_ng) > 0) {
    stop(str_c(
      "EC(VISITNUM=", visitnum, "): 空欄パターン一致チェック: NG(",
      paste(str_c(ec_blank_pattern_ng$ECTRT, "/", ec_blank_pattern_ng$variable, ": 生成=", ec_blank_pattern_ng$pattern_生成, "・実=", ec_blank_pattern_ng$pattern_実), collapse = ", "),
      ")"
    ))
  }
  cat("EC(VISITNUM=", visitnum, "): 空欄パターン一致チェック: OK(", paste(unique(ec_common_trts), collapse = ", "), ")\n", sep = "")
}

# PR
# 実データ(rawdata)のPR。生成データ(pr)との比較用
raw_pr <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/PR.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# prとraw_prの列名が(並び順を問わず)一致することを確認する
only_in_pr <- setdiff(names(pr), names(raw_pr))
only_in_raw_pr <- setdiff(names(raw_pr), names(pr))
if (length(only_in_pr) > 0 || length(only_in_raw_pr) > 0) {
  stop(str_c(
    "PR: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_pr) > 0) paste(only_in_pr, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_pr) > 0) paste(only_in_raw_pr, collapse = ", ") else "(なし)", ")"
  ))
}
cat("PR: 列名一致チェック: OK(", length(names(pr)), "列が並び順を除いて一致)\n", sep = "")

# PR(VISITNUM=700)
# VISITNUM=700(hsct_700)のレコードについて、PRTRTごとに各列の値の入り方(全空欄/一部空欄/値あり)と
# 値の種類を生成データ・実データで並べて表示する
summarise_pr_value_pattern_700 <- function(data) {
  data %>%
    filter(VISITNUM == "700") %>%
    pivot_longer(-PRTRT, names_to = "variable", values_to = "value") %>%
    group_by(PRTRT, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
pr_value_pattern_700 <- full_join(
  summarise_pr_value_pattern_700(pr), summarise_pr_value_pattern_700(raw_pr),
  by = c("PRTRT", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_pr))) %>%
  arrange(PRTRT, variable)
pr_value_pattern_700 %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("PR(VISITNUM=700/", PRTRT, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUM=700のレコードについて、PRTRTごとに各列が全空欄かどうかが生成データと実データで一致することを確認する
pr_common_trts_700 <- intersect(
  pr %>% filter(VISITNUM == "700") %>% pull(PRTRT),
  raw_pr %>% filter(VISITNUM == "700") %>% pull(PRTRT)
)
pr_blank_pattern_ng_700 <- pr_value_pattern_700 %>%
  filter(PRTRT %in% pr_common_trts_700) %>%
  filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
if (nrow(pr_blank_pattern_ng_700) > 0) {
  stop(str_c(
    "PR(VISITNUM=700): 空欄パターン一致チェック: NG(",
    paste(str_c(pr_blank_pattern_ng_700$PRTRT, "/", pr_blank_pattern_ng_700$variable, ": 生成=", pr_blank_pattern_ng_700$pattern_生成, "・実=", pr_blank_pattern_ng_700$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("PR(VISITNUM=700): 空欄パターン一致チェック: OK(", paste(unique(pr_common_trts_700), collapse = ", "), ")\n", sep = "")

# DS
# 実データ(rawdata)のDS。生成データ(ds)との比較用
raw_ds <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/DS.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# dsとraw_dsの列名が(並び順を問わず)一致することを確認する
only_in_ds <- setdiff(names(ds), names(raw_ds))
only_in_raw_ds <- setdiff(names(raw_ds), names(ds))
if (length(only_in_ds) > 0 || length(only_in_raw_ds) > 0) {
  stop(str_c(
    "DS: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_ds) > 0) paste(only_in_ds, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_ds) > 0) paste(only_in_raw_ds, collapse = ", ") else "(なし)", ")"
  ))
}
cat("DS: 列名一致チェック: OK(", length(names(ds)), "列が並び順を除いて一致)\n", sep = "")

# DS(discon・withdrawal)
# DSSPIDがdiscon(試験治療の中止・完了報告)・withdrawal(試験の中止・完了報告)のレコードについて、DSSPIDごとに
# 各列の値の入り方(全空欄/一部空欄/値あり)と値の種類を生成データ・実データで並べて表示する
# (DSTERMは種類が多く実データに無いものもあるため、シート全体で集計する)
ds_compare_spids <- c("discon", "withdrawal")
summarise_ds_value_pattern <- function(data) {
  data %>%
    filter(DSSPID %in% ds_compare_spids) %>%
    pivot_longer(-DSSPID, names_to = "variable", values_to = "value") %>%
    group_by(DSSPID, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
ds_value_pattern <- full_join(
  summarise_ds_value_pattern(ds), summarise_ds_value_pattern(raw_ds),
  by = c("DSSPID", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(DSSPID = factor(DSSPID, levels = ds_compare_spids), variable = factor(variable, levels = names(raw_ds))) %>%
  arrange(DSSPID, variable)
ds_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("DS(", DSSPID, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# DSSPIDごとに、各列が全空欄かどうかが生成データと実データで一致することを確認する
for (dsspid in ds_compare_spids) {
  ds_blank_pattern_ng <- ds_value_pattern %>%
    filter(DSSPID == dsspid & !is.na(pattern_生成) & !is.na(pattern_実)) %>%
    filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
  if (nrow(ds_blank_pattern_ng) > 0) {
    stop(str_c(
      "DS(", dsspid, "): 空欄パターン一致チェック: NG(",
      paste(str_c(ds_blank_pattern_ng$variable, ": 生成=", ds_blank_pattern_ng$pattern_生成, "・実=", ds_blank_pattern_ng$pattern_実), collapse = ", "),
      ")"
    ))
  }
  cat("DS(", dsspid, "): 空欄パターン一致チェック: OK\n", sep = "")
}

# DD
# 実データ(rawdata)のDD。生成データ(dd)との比較用
raw_dd <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/DD.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# ddとraw_ddの列名が(並び順を問わず)一致することを確認する
only_in_dd <- setdiff(names(dd), names(raw_dd))
only_in_raw_dd <- setdiff(names(raw_dd), names(dd))
if (length(only_in_dd) > 0 || length(only_in_raw_dd) > 0) {
  stop(str_c(
    "DD: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_dd) > 0) paste(only_in_dd, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_dd) > 0) paste(only_in_raw_dd, collapse = ", ") else "(なし)", ")"
  ))
}
cat("DD: 列名一致チェック: OK(", length(names(dd)), "列が並び順を除いて一致)\n", sep = "")

# DDSPID・DDTESTCDごとに、各列の値の入り方(全空欄/一部空欄/値あり)と値の種類を生成データ・実データで並べて表示する
summarise_dd_value_pattern <- function(data) {
  data %>%
    pivot_longer(-c(DDSPID, DDTESTCD), names_to = "variable", values_to = "value") %>%
    group_by(DDSPID, DDTESTCD, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
dd_value_pattern <- full_join(
  summarise_dd_value_pattern(dd), summarise_dd_value_pattern(raw_dd),
  by = c("DDSPID", "DDTESTCD", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_dd))) %>%
  arrange(DDSPID, DDTESTCD, variable)
dd_value_pattern %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("DD(", DDSPID, "/", DDTESTCD, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# 生成データ・実データの両方にあるDDSPID・DDTESTCDについて、各列が全空欄かどうかが一致することを確認する
dd_blank_pattern_ng <- dd_value_pattern %>%
  filter(!is.na(pattern_生成) & !is.na(pattern_実)) %>%
  filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
if (nrow(dd_blank_pattern_ng) > 0) {
  stop(str_c(
    "DD: 空欄パターン一致チェック: NG(",
    paste(str_c(dd_blank_pattern_ng$DDSPID, "/", dd_blank_pattern_ng$DDTESTCD, "/", dd_blank_pattern_ng$variable, ": 生成=", dd_blank_pattern_ng$pattern_生成, "・実=", dd_blank_pattern_ng$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("DD: 空欄パターン一致チェック: OK\n")

# 各ドメインの--SEQが、ドメイン全体で1から行数までの通し番号になっていることを確認する
c(list(AE = ae, DS = ds), other_domains) %>% check_seq_sequential()

# AE
# 実データ(rawdata)のAE。生成データ(ae)との比較用
raw_ae <- read_csv(
  file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test8/rawdata/AE.csv"),
  col_types = cols(.default = "c"), na = character(0)
)
# aeとraw_aeの列名が(並び順を問わず)一致することを確認する
only_in_ae <- setdiff(names(ae), names(raw_ae))
only_in_raw_ae <- setdiff(names(raw_ae), names(ae))
if (length(only_in_ae) > 0 || length(only_in_raw_ae) > 0) {
  stop(str_c(
    "AE: 列名一致チェック: NG(生成データのみ: ", if (length(only_in_ae) > 0) paste(only_in_ae, collapse = ", ") else "(なし)",
    " / 実データのみ: ", if (length(only_in_raw_ae) > 0) paste(only_in_raw_ae, collapse = ", ") else "(なし)", ")"
  ))
}
cat("AE: 列名一致チェック: OK(", length(names(ae)), "列が並び順を除いて一致)\n", sep = "")

# AE(重篤な有害事象報告)
summarise_ae_value_pattern_sae <- function(data) {
  data %>%
    filter(str_detect(AESPID, "^sae_report")) %>%
    pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
    group_by(variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
ae_value_pattern_sae <- full_join(
  summarise_ae_value_pattern_sae(ae), summarise_ae_value_pattern_sae(raw_ae),
  by = "variable", suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_ae))) %>%
  arrange(variable)
ae_value_pattern_sae %>%
  mutate(
    text_生成 = case_when(
      is.na(pattern_生成) ~ "(データなし)",
      pattern_生成 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_生成, "(", n_values_生成, "種: ", values_生成, ")")
    ),
    text_実 = case_when(
      is.na(pattern_実) ~ "(データなし)",
      pattern_実 == "全空欄" ~ "全空欄",
      TRUE ~ str_c(pattern_実, "(", n_values_実, "種: ", values_実, ")")
    )
  ) %>%
  with(cat(str_c("AE(sae_report) ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# 重篤な有害事象報告のレコードについて、各列が全空欄かどうかが生成データと実データで一致することを確認する
ae_blank_pattern_ng_sae <- ae_value_pattern_sae %>%
  filter(!is.na(pattern_生成) & !is.na(pattern_実)) %>%
  filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
if (nrow(ae_blank_pattern_ng_sae) > 0) {
  stop(str_c(
    "AE(sae_report): 空欄パターン一致チェック: NG(",
    paste(str_c(ae_blank_pattern_ng_sae$variable, ": 生成=", ae_blank_pattern_ng_sae$pattern_生成, "・実=", ae_blank_pattern_ng_sae$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("AE(sae_report): 空欄パターン一致チェック: OK\n")

# FA(有害事象報告に連動するブロック)
# 有害事象報告(重篤・非重篤)のシートのFAは、AE報告に連動するQHCAUSALブロック。FAOBJ/FAORRESが全て空欄の行は
# 出力されないため(#50)、出力された行はFAOBJ/FAORRESとも必須
tmp_fa_ae_linked <- fa %>% filter(str_detect(FASPID, "^(ae|sae_report)[0-9]+$"))
tmp_fa_ae_linked %>% check_not_empty("レコード有無チェック", domain_name = "FA(ae/sae_report)")
tmp_fa_ae_linked %>% check_required_vars(c("FAOBJ", "FAORRES"), domain_name = "FA(ae/sae_report)")
# FAORRESの選択肢はfixed_value_checks_csv_pathのFAORRES_2(QHCAUSAL)の行から取る
tmp_fa_ae_linked %>%
  rename(FAORRES_2 = FAORRES) %>%
  run_value_equals_checks_from_csv("FA", "FAORRES_2", fixed_value_checks_csv_path, extra_label = "ae/sae_report")
tmp_fa_ae_linked %>% check_values_subset_of("FATESTCD", "QHCAUSAL", domain_name = "FA(ae/sae_report)")

