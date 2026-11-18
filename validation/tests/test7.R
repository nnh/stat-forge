library(here)
rm(list = ls())
source(here("config.R"))

# check_value_equals(固定値チェック)用のCSV設定ファイルのパス。内容(チェックしたい固定値)は
# 試験ごとに異なるため、ここで指定する。リポジトリ外の任意の場所でよい
fixed_value_checks_csv_path <- file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test7/fixed_value_checks_test7.csv")

# Webツールの「ZIPで一括ダウンロード」(dummy_data.zip)を、ダウンロードフォルダに展開したフォルダ
other_domains_web_csv_dir <- fs::path_home("Downloads", "dummy_data")
dm_web_csv_path <- file.path(other_domains_web_csv_dir, "DM_dummy.csv")
ae_web_csv_path <- file.path(other_domains_web_csv_dir, "AE_dummy.csv")
ds_web_csv_path <- file.path(other_domains_web_csv_dir, "DS_dummy.csv")

# このファイル固定のjson_path
json_path <- file.path(box_root, "Datacenter/Users/ohtsuka/2026/stat-forge-test/test7/json/fortest7_261110_1342.json")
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

# test7個別チェック
# ここにドメインごとのチェックを追加していく(参考: tests/test1.R〜test6.R)
# data(domainドメイン)のtarget列(suffix付き)が、fixed_value_checks_csv_pathの期待値と一致することを確認する
run_target_value_checks <- function(data, domain) {
  str_c(target, suffix) %>% walk(~ run_value_equals_checks_from_csv(data, domain, .x, fixed_value_checks_csv_path))
}

# DM
c("RFICDTC", "BRTHDTC", "SEX", "RACE", "COUNTRY") %>% check_required_vars(dm, ., domain_name = "DM")
dm %>% check_date_before_today("BRTHDTC", domain_name = "DM")
dm %>% check_date_after_var_before_today("RFICDTC", "BRTHDTC", domain_name = "DM")
c("SEX", "RACE", "COUNTRY") %>% walk(~ run_value_equals_checks_from_csv(dm, "DM", .x, fixed_value_checks_csv_path))

# IE(eligibility)
# IETESTCDごとに、IETEST/IECAT/IEORRES(suffix付き)が固定値と一致することを確認する。
# IEORRESは必須ではない(空欄可)。IEDTC(確認日)はIEORRESが入っている行だけ必須・今日以前、
# IEORRESが空の行は空欄であることを確認する
run_ie_testcd_checks <- function(ie, ietestcd, suffix, fixed_value_checks_csv_path) {
  target_ie <- c("IETEST", "IECAT", "IEORRES")
  label <- str_c("IE(", ietestcd, ")")
  tmp_ie <- ie %>% filter(IESPID == "eligibility" & IETESTCD == ietestcd)
  tmp_ie %>% check_not_empty("レコード有無チェック", domain_name = label)
  orres_var <- str_c("IEORRES", suffix)
  tmp_ie <- tmp_ie %>% rename_with(~ str_c(.x, suffix), all_of(target_ie))
  str_c(target_ie, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_ie, "IE", .x, fixed_value_checks_csv_path))
  tmp_ie_done <- tmp_ie %>% filter(.data[[orres_var]] != "")
  tmp_ie_done %>% check_required_vars("IEDTC", domain_name = label)
  tmp_ie_done %>% check_date_before_today("IEDTC", domain_name = label)
  tmp_ie %>% filter(.data[[orres_var]] == "") %>% check_blank_vars("IEDTC", domain_name = label)
}

ie %>% run_ie_testcd_checks("INCL01", "_1", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("INCL02", "_2", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("INCL03", "_3", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("INCL04", "_4", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("INCL05a", "_5", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("INCL06", "_6", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("INCL07", "_7", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL01", "_8", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL02", "_9", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL03", "_10", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL04", "_11", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL05a", "_12", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL05b", "_13", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL06", "_14", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL07", "_15", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL08", "_16", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL09", "_17", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL10", "_18", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL11", "_19", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL12", "_20", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL13", "_21", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL14", "_22", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL15", "_23", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("INCL05", "_24", fixed_value_checks_csv_path)
ie %>% run_ie_testcd_checks("EXCL05", "_25", fixed_value_checks_csv_path)

# MH(premary_disease)
suffix <- "_1"
target <- c(
  "MHTERM", "MHCAT", "MHPRESP", "MHENRTPT", "MHENTPT", "MHEVDTYP",
  "MHLLT", "MHLLTCD", "MHDECOD", "MHPTCD", "MHHLT", "MHHLTCD", "MHHLGT", "MHHLGTCD",
  "MHBODSYS", "MHBDSYCD", "MHSOC", "MHSOCCD"
)
label <- "MH(premary_disease)"
tmp_mh_1 <- mh %>% filter(MHSPID == "premary_disease")
tmp_mh_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
# 各被験者に1件であること(DMの全被験者を対象にし、該当レコードが無い被験者は0件として数える)
dm %>%
  select(USUBJID) %>%
  left_join(tmp_mh_1 %>% count(USUBJID, name = "record_count"), by = "USUBJID") %>%
  mutate(record_count = coalesce(record_count, 0L)) %>%
  check_numeric_range("record_count", min_value = 1, max_value = 1, domain_name = label)
tmp_mh_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("MH")
tmp_mh_1 %>% check_required_vars("MHSTDTC", domain_name = label)
tmp_mh_1 %>% check_date_before_today("MHSTDTC", domain_name = label)
