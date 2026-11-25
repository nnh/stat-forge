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

# VISITNUM=100(Screening)のレコードについて、RSTESTCDごとに各列の値の入り方(全空欄/一部空欄/値あり)と
# 値の種類を生成データ・実データで並べて表示する
summarise_rs_value_pattern <- function(data) {
  data %>%
    filter(VISITNUM == "100") %>%
    pivot_longer(-RSTESTCD, names_to = "variable", values_to = "value") %>%
    group_by(RSTESTCD, variable) %>%
    summarise(
      pattern = case_when(all(value == "") ~ "全空欄", any(value == "") ~ "一部空欄", TRUE ~ "値あり"),
      n_values = n_distinct(value[value != ""]),
      values = paste(head(unique(value[value != ""]), 4), collapse = " | "),
      .groups = "drop"
    )
}
rs_value_pattern <- full_join(
  summarise_rs_value_pattern(rs), summarise_rs_value_pattern(raw_rs),
  by = c("RSTESTCD", "variable"), suffix = c("_生成", "_実")
) %>%
  mutate(variable = factor(variable, levels = names(raw_rs))) %>%
  arrange(RSTESTCD, variable)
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
  with(cat(str_c("RS(VISITNUM=100/", RSTESTCD, ") ", variable, "\n  生成: ", text_生成, "\n  実  : ", text_実, "\n"), sep = ""))

# VISITNUM=100のレコードについて、RSTESTCDごとに各列が全空欄かどうかが生成データと実データで一致することを確認する
rs_common_testcds <- intersect(
  rs %>% filter(VISITNUM == "100") %>% pull(RSTESTCD),
  raw_rs %>% filter(VISITNUM == "100") %>% pull(RSTESTCD)
)
rs_blank_pattern_ng <- rs_value_pattern %>%
  filter(RSTESTCD %in% rs_common_testcds) %>%
  filter((pattern_生成 == "全空欄") != (pattern_実 == "全空欄"))
if (nrow(rs_blank_pattern_ng) > 0) {
  stop(str_c(
    "RS(VISITNUM=100): 空欄パターン一致チェック: NG(",
    paste(str_c(rs_blank_pattern_ng$RSTESTCD, "/", rs_blank_pattern_ng$variable, ": 生成=", rs_blank_pattern_ng$pattern_生成, "・実=", rs_blank_pattern_ng$pattern_実), collapse = ", "),
    ")"
  ))
}
cat("RS(VISITNUM=100): 空欄パターン一致チェック: OK(", paste(unique(rs_common_testcds), collapse = ", "), ")\n", sep = "")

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
