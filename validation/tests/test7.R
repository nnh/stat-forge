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

# CV(lab_day_baseline)
# CVTESTCDごとに、target_cv(suffix付き)が固定値と一致することを確認する。
# CVSTATがNOT DONEの行はCVORRESが空欄、それ以外の行はCVORRESが必須で、min_value〜max_valueの範囲内であること。
# CVDTCはCVORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
# (LVEFはCVSTATが無く、CVORRES・CVDTCとも無条件で必須。CVMETHODは選択肢)
run_cv_testcd_checks <- function(cv, cvspid, cvtestcd, suffix, target_cv, min_value, max_value, fixed_value_checks_csv_path) {
  label <- str_c("CV(", cvspid, "/", cvtestcd, ")")
  tmp_cv <- cv %>% filter(CVSPID == cvspid & CVTESTCD == cvtestcd)
  tmp_cv %>% check_not_empty("レコード有無チェック", domain_name = label)
  tmp_cv_renamed <- tmp_cv %>% rename_with(~ str_c(.x, suffix), all_of(target_cv))
  str_c(target_cv, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_cv_renamed, "CV", .x, fixed_value_checks_csv_path))
  tmp_cv %>% filter(CVSTAT == "NOT DONE") %>% check_blank_vars("CVORRES", domain_name = label)
  tmp_cv_done <- tmp_cv %>% filter(CVSTAT != "NOT DONE")
  tmp_cv_done %>% check_required_vars("CVORRES", domain_name = label)
  tmp_cv_done %>% check_numeric_range("CVORRES", min_value = min_value, max_value = max_value, domain_name = label)
  tmp_cv_orres <- tmp_cv %>% filter(CVORRES != "")
  tmp_cv_orres %>% check_required_vars("CVDTC", domain_name = label)
  tmp_cv_orres %>% check_date_before_today("CVDTC", domain_name = label)
}

target_cv <- c("CVTEST", "CVCAT", "CVORRESU", "CVMETHOD", "CVBLFL", "VISITNUM", "CVSTAT")
cv %>% run_cv_testcd_checks("lab_day_baseline", "IVS", "_10", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "PW", "_9", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "MNIDEVD", "_2", c(target_cv, "CVLOC"), 0, 199, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "LVFS", "_1", target_cv, 0, 100, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "LVEF", "_6", setdiff(target_cv, "CVSTAT"), 0, 100, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "TMFE", "_3", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "TMFA", "_4", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "TMFDT", "_5", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "TDIES", "_8", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_day_baseline", "TDIEL", "_7", target_cv, 0, 999, fixed_value_checks_csv_path)

# DM
c("RFICDTC", "BRTHDTC", "SEX", "RACE", "COUNTRY") %>% check_required_vars(dm, ., domain_name = "DM")
dm %>% check_date_before_today("BRTHDTC", domain_name = "DM")
dm %>% check_date_after_var_before_today("RFICDTC", "BRTHDTC", domain_name = "DM")
c("SEX", "RACE", "COUNTRY") %>% walk(~ run_value_equals_checks_from_csv(dm, "DM", .x, fixed_value_checks_csv_path))

# DA(treatment_day_1、DATESTCD=DISPAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)、DADTCは今日以前であること
suffix <- "_1"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_day_1/DISPAMT)"
tmp_da_1 <- da %>% filter(DASPID == "treatment_day_1")
tmp_da_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_1 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_1 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_1 %>% check_date_before_today("DADTC", domain_name = label)

# EC(treatment_day_1)
# ECDOSTOT・ECSTDTCは無条件で必須(presence: {})。ECDOSTOTは数値であること(範囲指定なし)。
# ECSTDTCは同じシートのDADTC(処方日、field6)以降・今日以前であること
suffix <- "_1"
target <- c("ECTRT", "ECMOOD", "ECDOSU", "ECDOSFRM", "ECROUTE")
label <- "EC(treatment_day_1)"
tmp_ec_1 <- ec %>% filter(ECSPID == "treatment_day_1")
tmp_ec_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ec_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("EC")
tmp_ec_1 %>% check_required_vars(c("ECDOSTOT", "ECSTDTC"), domain_name = label)
tmp_ec_1 %>% check_numeric_range("ECDOSTOT", min_value = NA, max_value = NA, domain_name = label)
tmp_ec_1 %>%
  left_join(da %>% filter(DASPID == "treatment_day_1") %>% select(USUBJID, DADTC), by = "USUBJID") %>%
  check_date_after_var_before_today("ECSTDTC", "DADTC", domain_name = label)

# EG(lab_day_baseline)
# EGTESTCD×EGMETHODのブロックごとに、target_eg(suffix付き)が固定値と一致することを確認する
# (EGHRMNはEGMETHODあり(ホルター心電図)となしの2ブロックあるため、EGMETHODでも絞り込む)。
# EGSTATがNOT DONEの行はEGORRESが空欄、それ以外の行はEGORRESが必須で、min_value〜max_valueの範囲内であること
# (min_value/max_valueがNAなら数値であることのみ確認)。
# 選択肢(radio_button)のEGORRESはorres_numeric=FALSEにし、target_egにEGORRESを含めてCSVの選択肢でチェックする。
# EGDTCはEGORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
run_eg_block_checks <- function(eg, egspid, egtestcd, egmethod, suffix, target_eg, min_value, max_value, fixed_value_checks_csv_path, orres_numeric = TRUE) {
  label <- str_c("EG(", egspid, "/", egtestcd, if (egmethod == "") "" else str_c("/", egmethod), ")")
  tmp_eg <- eg %>% filter(EGSPID == egspid & EGTESTCD == egtestcd & EGMETHOD == egmethod)
  tmp_eg %>% check_not_empty("レコード有無チェック", domain_name = label)
  tmp_eg_renamed <- tmp_eg %>% rename_with(~ str_c(.x, suffix), all_of(target_eg))
  str_c(target_eg, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_eg_renamed, "EG", .x, fixed_value_checks_csv_path))
  tmp_eg %>% filter(EGSTAT == "NOT DONE") %>% check_blank_vars("EGORRES", domain_name = label)
  tmp_eg_done <- tmp_eg %>% filter(EGSTAT != "NOT DONE")
  tmp_eg_done %>% check_required_vars("EGORRES", domain_name = label)
  if (orres_numeric) {
    tmp_eg_done %>% check_numeric_range("EGORRES", min_value = min_value, max_value = max_value, domain_name = label)
  }
  tmp_eg_orres <- tmp_eg %>% filter(EGORRES != "")
  tmp_eg_orres %>% check_required_vars("EGDTC", domain_name = label)
  tmp_eg_orres %>% check_date_before_today("EGDTC", domain_name = label)
}

target_eg_holter <- c("EGTEST", "EGORRESU", "VISITNUM", "EGSTAT", "EGBLFL", "EGMETHOD")
target_eg_no_method <- setdiff(target_eg_holter, "EGMETHOD")
eg %>% run_eg_block_checks("lab_day_baseline", "EGHRMN", "", "_1", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "PRINTNOS", "", "_2", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "QRSINNOS", "", "_3", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "QTCUNS", "", "_4", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "EGHRMN", "HOLTER CONTINUOUS ECG RECORDING", "_5", target_eg_holter, 0, 400, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "EGHRMAX", "HOLTER CONTINUOUS ECG RECORDING", "_6", target_eg_holter, 0, 500, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "EGHRMIN", "HOLTER CONTINUOUS ECG RECORDING", "_7", target_eg_holter, 0, 300, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "SPRARRC", "HOLTER CONTINUOUS ECG RECORDING", "_8", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_day_baseline", "VTARRC", "HOLTER CONTINUOUS ECG RECORDING", "_9", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
target_eg_holter_categorical <- c(setdiff(target_eg_holter, "EGORRESU"), "EGORRES")
eg %>% run_eg_block_checks("lab_day_baseline", "CSVTARRY", "HOLTER CONTINUOUS ECG RECORDING", "_10", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
eg %>% run_eg_block_checks("lab_day_baseline", "AVCOND", "HOLTER CONTINUOUS ECG RECORDING", "_11", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)

# FT(lab_day_baseline)
# FTTESTCD×FTSCATのブロックごとに、target_ft(suffix付き)が固定値と一致することを確認する。
# has_stat=TRUEのブロック(FTSTATあり)は、FTSTATがNOT DONEの行はFTORRESが空欄、それ以外の行はFTORRESが必須。
# has_stat=FALSEのブロックはFTORRESの必須条件が無いため必須チェックはしない。
# FTORRESが入っている行は数値でmin_value〜max_valueの範囲内、FTDTCが必須(validate_presence_if: ORRES.present?)・今日以前であること。
# FTSCATが無いブロックはftscatに""を指定する。選択肢(radio_button)のFTORRESはorres_numeric=FALSEにし、
# target_ftにFTORRESを含めてCSVの選択肢でチェックする
run_ft_block_checks <- function(ft, ftspid, fttestcd, ftscat, suffix, target_ft, has_stat, min_value, max_value, fixed_value_checks_csv_path, orres_numeric = TRUE) {
  label <- str_c("FT(", ftspid, "/", fttestcd, if (ftscat == "") "" else str_c("/", ftscat), ")")
  tmp_ft <- ft %>% filter(FTSPID == ftspid & FTTESTCD == fttestcd & FTSCAT == ftscat)
  tmp_ft %>% check_not_empty("レコード有無チェック", domain_name = label)
  tmp_ft_renamed <- tmp_ft %>% rename_with(~ str_c(.x, suffix), all_of(target_ft))
  str_c(target_ft, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_ft_renamed, "FT", .x, fixed_value_checks_csv_path))
  if (has_stat) {
    tmp_ft %>% filter(FTSTAT == "NOT DONE") %>% check_blank_vars("FTORRES", domain_name = label)
    tmp_ft %>% filter(FTSTAT != "NOT DONE") %>% check_required_vars("FTORRES", domain_name = label)
  }
  tmp_ft_orres <- tmp_ft %>% filter(FTORRES != "")
  if (orres_numeric) {
    tmp_ft_orres %>% check_numeric_range("FTORRES", min_value = min_value, max_value = max_value, domain_name = label)
  }
  tmp_ft_orres %>% check_required_vars("FTDTC", domain_name = label)
  tmp_ft_orres %>% check_date_before_today("FTDTC", domain_name = label)
}

target_ft_time <- c("FTTEST", "FTCAT", "FTSCAT", "VISITNUM", "FTORRESU", "FTSTAT", "FTREPNUM", "FTBLFL")
target_ft_pegs <- c("FTTEST", "FTCAT", "FTSCAT", "VISITNUM", "FTBLFL")
target_ft_pegs_rep <- c(target_ft_pegs, "FTREPNUM")
ft %>% run_ft_block_checks("lab_day_baseline", "NHPT0101", "DOMINANT HAND", "_1", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_day_baseline", "NHPT0103", "DOMINANT HAND", "_2", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_day_baseline", "NHPT0104", "DOMINANT HAND", "_3", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_day_baseline", "NHPT0101", "NON-DOMINANT HAND", "_4", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_day_baseline", "NHPT0103", "NON-DOMINANT HAND", "_5", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_day_baseline", "NHPT0104", "NON-DOMINANT HAND", "_6", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)

# FT(pul_2_baseline)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0223", "", "_7", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0224", "", "_8", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0225", "", "_9", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0226", "", "_10", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0227", "", "_11", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL02A", "", "_12", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
# PUL0201〜PUL0206はEntry Item(PUL02AのFTORRES、field187)によって必須条件が変わる。
# Entry Itemが0〜2の被験者はFTSTATが必須(validate_presence_if: field187==0 || field187==1 || field187==2)、
# 3〜6でFTSTATが空の被験者はFTORRESが必須(validate_presence_if: STAT.blank? && (field187==3 || ... || field187==6))。
# Entry Itemが空(未実施)の被験者はどちらも必須ではない。FTSTATがNOT DONEの行はFTORRESが空欄であること
run_ft_pul_entry_checks <- function(ft, ftspid, fttestcd, suffix, fixed_value_checks_csv_path) {
  ft %>% run_ft_block_checks(ftspid, fttestcd, "", suffix, c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), FALSE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
  label <- str_c("FT(", ftspid, "/", fttestcd, ")")
  entry_item <- ft %>% filter(FTSPID == ftspid & FTTESTCD == "PUL02A") %>% select(USUBJID, entry_item = FTORRES)
  tmp_ft <- ft %>% filter(FTSPID == ftspid & FTTESTCD == fttestcd) %>% left_join(entry_item, by = "USUBJID")
  tmp_ft %>% filter(entry_item %in% c("0", "1", "2")) %>% check_required_vars("FTSTAT", domain_name = str_c("FT(", ftspid, "/", fttestcd, "/Entry Item 0〜2)"))
  tmp_ft %>% filter(entry_item %in% c("3", "4", "5", "6") & FTSTAT == "") %>% check_required_vars("FTORRES", domain_name = str_c("FT(", ftspid, "/", fttestcd, "/Entry Item 3〜6)"))
  tmp_ft %>% filter(FTSTAT == "NOT DONE") %>% check_blank_vars("FTORRES", domain_name = label)
}

ft %>% run_ft_pul_entry_checks("pul_2_baseline", "PUL0201", "_13", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_baseline", "PUL0202", "_14", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_baseline", "PUL0203", "_15", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_baseline", "PUL0204", "_16", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_baseline", "PUL0205", "_17", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_baseline", "PUL0206", "_18", fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0207", "", "_19", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0208", "", "_20", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0209", "", "_21", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0210", "", "_22", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0211", "", "_23", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0212", "", "_24", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0213", "", "_25", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0214", "", "_26", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0215", "", "_27", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0216", "", "_28", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0217", "", "_29", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0218", "", "_30", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0219", "", "_31", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0220", "", "_32", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0221", "", "_33", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_baseline", "PUL0222", "", "_34", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)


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


# LB(lab_day_baseline)
# LBTESTCDごとに、target_lb(suffix付き)が固定値と一致することを確認する。
# LBSTATがNOT DONEの行はLBORRESが空欄、それ以外の行はLBORRESが必須で、min_value〜max_valueの範囲内であること。
# 選択肢(radio_button)のLBORRESはmin_value/max_valueをNAにし、target_lbにLBORRESを含めてCSVの選択肢でチェックする。
# LBDTCはLBORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
run_lb_testcd_checks <- function(lb, lbspid, lbtestcd, suffix, target_lb, min_value, max_value, fixed_value_checks_csv_path) {
  label <- str_c("LB(", lbspid, "/", lbtestcd, ")")
  tmp_lb <- lb %>% filter(LBSPID == lbspid & LBTESTCD == lbtestcd)
  tmp_lb %>% check_not_empty("レコード有無チェック", domain_name = label)
  tmp_lb_renamed <- tmp_lb %>% rename_with(~ str_c(.x, suffix), all_of(target_lb))
  str_c(target_lb, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_lb_renamed, "LB", .x, fixed_value_checks_csv_path))
  tmp_lb %>% filter(LBSTAT == "NOT DONE") %>% check_blank_vars("LBORRES", domain_name = label)
  tmp_lb_done <- tmp_lb %>% filter(LBSTAT != "NOT DONE")
  tmp_lb_done %>% check_required_vars("LBORRES", domain_name = label)
  if (!(is.na(min_value) && is.na(max_value))) {
    tmp_lb_done %>% check_numeric_range("LBORRES", min_value = min_value, max_value = max_value, domain_name = label)
  }
  tmp_lb_orres <- tmp_lb %>% filter(LBORRES != "")
  tmp_lb_orres %>% check_required_vars("LBDTC", domain_name = label)
  tmp_lb_orres %>% check_date_before_today("LBDTC", domain_name = label)
}

target_lb_numeric <- c("LBTEST", "LBCAT", "LBORRESU", "LBSPEC", "LBBLFL", "VISITNUM", "LBSTAT")
target_lb_categorical <- c("LBTEST", "LBCAT", "LBORRES", "LBSPEC", "LBBLFL", "VISITNUM", "LBSTAT")
lb %>% run_lb_testcd_checks("lab_day_baseline", "RBC", "_1", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "HGB", "_2", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "HCT", "_3", target_lb_numeric, 0, 100, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "WBC", "_4", setdiff(target_lb_numeric, "LBSTAT"), 1000, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "EOS", "_5", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "PLAT", "_6", setdiff(target_lb_numeric, "LBSTAT"), 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "BNPPRONT", "_7", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "TROPONI", "_8", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "CK", "_9", target_lb_numeric, 0, 200000, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "AST", "_10", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "ALT", "_11", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "GGT", "_12", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "ALP", "_13", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "UREAN", "_14", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "CREAT", "_15", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "SODIUM", "_16", target_lb_numeric, 100, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "K", "_17", target_lb_numeric, 0, 9, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "CL", "_18", target_lb_numeric, 50, 200, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "IGE", "_19", target_lb_numeric, 0, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "CRP", "_20", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "ANP", "_21", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "LDH", "_22", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "BILI", "_23", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "CYURIAC", "_24", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "CYSTATC", "_25", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "PROT", "_26", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "GLUC", "_27", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "OCCBLD", "_28", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "OH8DXG2", "_29", c(target_lb_numeric, "LBREASND"), 0, 999, fixed_value_checks_csv_path)
target_lb_method <- c(setdiff(target_lb_numeric, "LBSPEC"), "LBMETHOD")
lb %>% run_lb_testcd_checks("lab_day_baseline", "PO2", "_30", target_lb_method, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_day_baseline", "PCO2", "_31", target_lb_method, 0, 199, fixed_value_checks_csv_path)
# OH8DXG2のLBREASNDはLBSTATが入っている行だけ必須(validate_presence_if: STAT.present?)
lb %>%
  filter(LBSPID == "lab_day_baseline" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_day_baseline/OH8DXG2)")
# PO2のLBMETHODはLBORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)
lb %>%
  filter(LBSPID == "lab_day_baseline" & LBTESTCD == "PO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_day_baseline/PO2)")
# PCO2のLBMETHODはLBORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)
lb %>%
  filter(LBSPID == "lab_day_baseline" & LBTESTCD == "PCO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_day_baseline/PCO2)")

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

# MK(lab_day_baseline、MKTESTCD=GRIPSTR)
# MKLAT(左右)のブロックごとに、MKTESTCD/MKTEST/MKLOC/VISITNUM/MKORRESU/MKSTAT/MKBLFL(suffix付き)が固定値と一致することを確認する。
# MKSTATがNOT DONEの行はMKORRESが空欄、それ以外の行はMKORRESが必須で、min_value〜max_valueの範囲内であること。
# MKDTCはMKORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
run_mk_lat_checks <- function(mk, mkspid, mklat, suffix, min_value, max_value, fixed_value_checks_csv_path) {
  target_mk <- c("MKTESTCD", "MKTEST", "MKLOC", "VISITNUM", "MKORRESU", "MKSTAT", "MKBLFL")
  label <- str_c("MK(", mkspid, "/", mklat, ")")
  tmp_mk <- mk %>% filter(MKSPID == mkspid & MKLAT == mklat)
  tmp_mk %>% check_not_empty("レコード有無チェック", domain_name = label)
  tmp_mk_renamed <- tmp_mk %>% rename_with(~ str_c(.x, suffix), all_of(target_mk))
  str_c(target_mk, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_mk_renamed, "MK", .x, fixed_value_checks_csv_path))
  tmp_mk %>% filter(MKSTAT == "NOT DONE") %>% check_blank_vars("MKORRES", domain_name = label)
  tmp_mk_done <- tmp_mk %>% filter(MKSTAT != "NOT DONE")
  tmp_mk_done %>% check_required_vars("MKORRES", domain_name = label)
  tmp_mk_done %>% check_numeric_range("MKORRES", min_value = min_value, max_value = max_value, domain_name = label)
  tmp_mk_orres <- tmp_mk %>% filter(MKORRES != "")
  tmp_mk_orres %>% check_required_vars("MKDTC", domain_name = label)
  tmp_mk_orres %>% check_date_before_today("MKDTC", domain_name = label)
}

mk %>% run_mk_lat_checks("lab_day_baseline", "RIGHT", "_1", 0, 999, fixed_value_checks_csv_path)
mk %>% run_mk_lat_checks("lab_day_baseline", "LEFT", "_2", 0, 999, fixed_value_checks_csv_path)

# RE(lab_day_baseline)
# RETESTCD×REORRESUのブロックごとに、target_re(suffix付き)が固定値と一致することを確認する
# (PEFPPはREORRESUが%とL/minの2ブロックあるため、REORRESUでも絞り込む)。
# RESTATがNOT DONEの行はREORRESが空欄、それ以外の行はREORRESが必須で、min_value〜max_valueの範囲内であること。
# REDTCはREORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
# (FVCPP/ODI/AHIはRESTATが無く、REORRES・REDTCとも無条件で必須)
run_re_block_checks <- function(re, respid, retestcd, reorresu, suffix, target_re, min_value, max_value, fixed_value_checks_csv_path) {
  label <- str_c("RE(", respid, "/", retestcd, if (reorresu == "") "" else str_c("/", reorresu), ")")
  tmp_re <- re %>% filter(RESPID == respid & RETESTCD == retestcd & REORRESU == reorresu)
  tmp_re %>% check_not_empty("レコード有無チェック", domain_name = label)
  tmp_re_renamed <- tmp_re %>% rename_with(~ str_c(.x, suffix), all_of(target_re))
  str_c(target_re, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_re_renamed, "RE", .x, fixed_value_checks_csv_path))
  tmp_re %>% filter(RESTAT == "NOT DONE") %>% check_blank_vars("REORRES", domain_name = label)
  tmp_re_done <- tmp_re %>% filter(RESTAT != "NOT DONE")
  tmp_re_done %>% check_required_vars("REORRES", domain_name = label)
  tmp_re_done %>% check_numeric_range("REORRES", min_value = min_value, max_value = max_value, domain_name = label)
  tmp_re_orres <- tmp_re %>% filter(REORRES != "")
  tmp_re_orres %>% check_required_vars("REDTC", domain_name = label)
  tmp_re_orres %>% check_date_before_today("REDTC", domain_name = label)
}

target_re <- c("RETEST", "REORRESU", "REMETHOD", "REBLFL", "VISITNUM", "RESTAT")
re %>% run_re_block_checks("lab_day_baseline", "FVC", "mL", "_3", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_day_baseline", "FVCPP", "%", "_5", setdiff(target_re, c("RESTAT", "REMETHOD")), 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_day_baseline", "PEFPP", "L/min", "_4", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_day_baseline", "PEFPP", "%", "_1", target_re, 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_day_baseline", "AHI", "", "_7", setdiff(target_re, c("REORRESU", "RESTAT", "REMETHOD")), 0, 99, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_day_baseline", "ODI", "%", "_6", setdiff(target_re, "RESTAT"), 0, 100, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_day_baseline", "MAOS", "%", "_2", target_re, 0, 100, fixed_value_checks_csv_path)

# RS(lab_day_baseline、RSTESTCD=ADL)
# RSSTATがNOT DONEの行はRSORRESが空欄、それ以外の行はRSORRESが必須。
# RSDTCはRSORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
suffix <- "_1"
target <- c("RSTESTCD", "RSTEST", "VISITNUM", "RSSTAT", "RSBLFL")
label <- "RS(lab_day_baseline/ADL)"
tmp_rs_1 <- rs %>% filter(RSSPID == "lab_day_baseline")
tmp_rs_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_rs_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("RS")
tmp_rs_1 %>% filter(RSSTAT == "NOT DONE") %>% check_blank_vars("RSORRES", domain_name = label)
tmp_rs_1 %>% filter(RSSTAT != "NOT DONE") %>% check_required_vars("RSORRES", domain_name = label)
target <- "RSORRES"
tmp_rs_1_orres <- tmp_rs_1 %>% filter(RSORRES != "")
tmp_rs_1_orres %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("RS")
tmp_rs_1_orres %>% check_required_vars("RSDTC", domain_name = label)
tmp_rs_1_orres %>% check_date_before_today("RSDTC", domain_name = label)

# SC(lab_day_baseline、SCTESTCD=HANDDOM)
# SCSTATがNOT DONEの行はSCORRESが空欄、それ以外の行はSCORRESが必須。
# SCDTCはSCORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
suffix <- "_1"
target <- c("SCTESTCD", "SCTEST", "SCSTAT")
label <- "SC(lab_day_baseline/HANDDOM)"
tmp_sc_1 <- sc %>% filter(SCSPID == "lab_day_baseline")
tmp_sc_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_sc_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("SC")
tmp_sc_1 %>% filter(SCSTAT == "NOT DONE") %>% check_blank_vars("SCORRES", domain_name = label)
tmp_sc_1 %>% filter(SCSTAT != "NOT DONE") %>% check_required_vars("SCORRES", domain_name = label)
target <- "SCORRES"
tmp_sc_1_orres <- tmp_sc_1 %>% filter(SCORRES != "")
tmp_sc_1_orres %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("SC")
tmp_sc_1_orres %>% check_required_vars("SCDTC", domain_name = label)
tmp_sc_1_orres %>% check_date_before_today("SCDTC", domain_name = label)

# SUPPQUAL(premary_disease、QNAM=MHMETHOD)
suffix <- "_1"
target <- c("RDOMAIN", "QNAM", "QLABEL", "QVAL", "QORIG")
label <- "SUPPQUAL(MHMETHOD)"
tmp_suppqual_1 <- suppqual %>% filter(QNAM == "MHMETHOD")
tmp_suppqual_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
# 各被験者に1件であること(DMの全被験者を対象にし、該当レコードが無い被験者は0件として数える)
dm %>%
  select(USUBJID) %>%
  left_join(tmp_suppqual_1 %>% count(USUBJID, name = "record_count"), by = "USUBJID") %>%
  mutate(record_count = coalesce(record_count, 0L)) %>%
  check_numeric_range("record_count", min_value = 1, max_value = 1, domain_name = label)
tmp_suppqual_1 %>% check_required_vars("QVAL", domain_name = label)
tmp_suppqual_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("SUPPQUAL")

# VS(lab_day_baseline)
# VSTESTCDごとに、VSTEST/VSORRESU/VSBLFL/VISITNUM/VSSTAT(suffix付き)が固定値と一致することを確認する。
# VSSTATがNOT DONEの行はVSORRESが空欄、それ以外の行はVSORRESが必須で、min_value〜max_valueの範囲内であること。
# VSDTCはVSORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
run_vs_testcd_checks <- function(vs, vsspid, vstestcd, suffix, min_value, max_value, fixed_value_checks_csv_path) {
  target_vs <- c("VSTEST", "VSORRESU", "VSBLFL", "VISITNUM", "VSSTAT")
  label <- str_c("VS(", vsspid, "/", vstestcd, ")")
  tmp_vs <- vs %>% filter(VSSPID == vsspid & VSTESTCD == vstestcd)
  tmp_vs %>% check_not_empty("レコード有無チェック", domain_name = label)
  tmp_vs_renamed <- tmp_vs %>% rename_with(~ str_c(.x, suffix), all_of(target_vs))
  str_c(target_vs, suffix) %>% walk(~ run_value_equals_checks_from_csv(tmp_vs_renamed, "VS", .x, fixed_value_checks_csv_path))
  tmp_vs %>% filter(VSSTAT == "NOT DONE") %>% check_blank_vars("VSORRES", domain_name = label)
  tmp_vs_done <- tmp_vs %>% filter(VSSTAT != "NOT DONE")
  tmp_vs_done %>% check_required_vars("VSORRES", domain_name = label)
  tmp_vs_done %>% check_numeric_range("VSORRES", min_value = min_value, max_value = max_value, domain_name = label)
  tmp_vs_orres <- tmp_vs %>% filter(VSORRES != "")
  tmp_vs_orres %>% check_required_vars("VSDTC", domain_name = label)
  tmp_vs_orres %>% check_date_before_today("VSDTC", domain_name = label)
}

vs %>% run_vs_testcd_checks("lab_day_baseline", "HEIGHT", "_1", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_day_baseline", "WEIGHT", "_2", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_day_baseline", "SYSBP", "_3", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_day_baseline", "DIABP", "_4", 0, 200, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_day_baseline", "TEMP", "_5", 20, 45, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_day_baseline", "PULSE", "_6", 0, 400, fixed_value_checks_csv_path)

