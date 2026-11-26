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

# AE(ae、繰り返しシートのためAESPIDはae1, ae2, ...)
# AESER/AETOXGR/AEACN/AEREL/AEOUTが選択肢の範囲内であること。AETERM(MedDRA入力のためMedDRA階層の各変数も)・
# AETOXGR・AESTDTC・AESER・AEACN・AEREL・AEOUT・AEENDTCは無条件で必須(presence)。
# 重篤の理由(AESDTH/AESLIFE/AESHOSP/AESDISAB/AESCONG/AESMIE)はAESER=="Y"の行だけ必須
# (validate_presence_if: field6=='Y')・選択肢(Y/N)の範囲内、AESER=="N"の行は空欄であること。
# AESTDTCは今日以前、AEENDTCはAESTDTC以降・今日以前であること
suffix <- "_1"
target <- c("AETOXGR", "AESER", "AEACN", "AEREL", "AEOUT")
label <- "AE(ae)"
tmp_ae_1 <- ae %>% filter(str_detect(AESPID, "^ae\\d+$"))
tmp_ae_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ae_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("AE")
tmp_ae_1 %>% check_required_vars(
  c(
    "AETERM", "AELLT", "AELLTCD", "AEDECOD", "AEPTCD", "AEHLT", "AEHLTCD", "AEHLGT", "AEHLGTCD",
    "AEBODSYS", "AEBDSYCD", "AESOC", "AESOCCD",
    "AETOXGR", "AESTDTC", "AESER", "AEACN", "AEREL", "AEOUT", "AEENDTC"
  ),
  domain_name = label
)
target <- c("AESDTH", "AESLIFE", "AESHOSP", "AESDISAB", "AESCONG", "AESMIE")
tmp_ae_1_ser <- tmp_ae_1 %>% filter(AESER == "Y")
tmp_ae_1_ser %>% check_required_vars(target, domain_name = label)
tmp_ae_1_ser %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("AE")
tmp_ae_1 %>% filter(AESER == "N") %>% check_blank_vars(target, domain_name = label)
tmp_ae_1 %>% check_date_before_today("AESTDTC", domain_name = label)
tmp_ae_1 %>% check_date_after_var_before_today("AEENDTC", "AESTDTC", domain_name = label)

# CE(event_cardio)
# CETERM/CEPRESPが固定値、CEOCCURが選択肢(Y/N)の範囲内であること。CEOCCURは無条件で必須(presence: {})。
# CEDTCはCEOCCUR=="Y"の行だけ必須(validate_presence_if: field4=='Y')・今日以前であること
suffix <- "_1"
target <- c("CETERM", "CEPRESP", "CEOCCUR")
label <- "CE(event_cardio)"
tmp_ce_1 <- ce %>% filter(CESPID == "event_cardio")
tmp_ce_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ce_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("CE")
tmp_ce_1 %>% check_required_vars("CEOCCUR", domain_name = label)
tmp_ce_1_occur <- tmp_ce_1 %>% filter(CEOCCUR == "Y")
tmp_ce_1_occur %>% check_required_vars("CEDTC", domain_name = label)
tmp_ce_1_occur %>% check_date_before_today("CEDTC", domain_name = label)

# CE(event_artificial_resp)
# CETERM/CEPRESPが固定値、CEOCCURが選択肢(Y/N)の範囲内であること。CEOCCURは無条件で必須(presence: {})。
# CEDTCはCEOCCUR=="Y"の行だけ必須(validate_presence_if: field4=='Y')・今日以前であること
suffix <- "_2"
target <- c("CETERM", "CEPRESP", "CEOCCUR")
label <- "CE(event_artificial_resp)"
tmp_ce_2 <- ce %>% filter(CESPID == "event_artificial_resp")
tmp_ce_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ce_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("CE")
tmp_ce_2 %>% check_required_vars("CEOCCUR", domain_name = label)
tmp_ce_2_occur <- tmp_ce_2 %>% filter(CEOCCUR == "Y")
tmp_ce_2_occur %>% check_required_vars("CEDTC", domain_name = label)
tmp_ce_2_occur %>% check_date_before_today("CEDTC", domain_name = label)

# CM(prior_drug、繰り返しシートのためCMSPIDはprior_drug1, prior_drug2, ...)
# CMCATが固定値、CMSCAT/CMDOSU/CMDOSFRQ/CMENRFが選択肢の範囲内であること
# (CMDOSU/CMDOSFRQはCMSCAT=="OTHER"なら空欄、CMENRFは任意のため空欄も許容)。
# CMTRT・CMSCAT・CMSTDTCは必須(presence / validate_presence_if: TRT.present?)、CMSTDTCは今日以前であること。
# CMDOSTOT・CMDOSU・CMDOSFRQはCMSCAT!="OTHER"の行だけ必須(validate_presence_if: field22!='OTHER')、CMDOSTOTは数値であること。
# CMSCAT=="OTHER"の行は、flip_flopsにより3項目が表示されないため空欄であること
# CMENDTCはCMENRFが空欄の行だけ必須(validate_presence_if: TRT.present? && ENRF.blank?)・CMSTDTC以降・今日以前であること
suffix <- "_1"
target <- c("CMCAT", "CMSCAT", "CMDOSU", "CMDOSFRQ", "CMENRF")
label <- "CM(prior_drug)"
tmp_cm_1 <- cm %>% filter(str_detect(CMSPID, "^prior_drug\\d+$"))
tmp_cm_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_cm_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("CM")
tmp_cm_1 %>% check_required_vars(c("CMTRT", "CMSCAT", "CMSTDTC"), domain_name = label)
tmp_cm_1 %>% check_date_before_today("CMSTDTC", domain_name = label)
tmp_cm_1_dose <- tmp_cm_1 %>% filter(CMSCAT != "OTHER")
tmp_cm_1_dose %>% check_required_vars(c("CMDOSTOT", "CMDOSU", "CMDOSFRQ"), domain_name = label)
tmp_cm_1 %>% filter(CMSCAT == "OTHER") %>% check_blank_vars(c("CMDOSTOT", "CMDOSU", "CMDOSFRQ"), domain_name = label)
tmp_cm_1 %>% filter(CMDOSTOT != "") %>% check_numeric_range("CMDOSTOT", min_value = NA, max_value = NA, domain_name = label)
tmp_cm_1 %>% filter(CMENRF == "") %>% check_required_vars("CMENDTC", domain_name = label)
tmp_cm_1 %>% filter(CMENDTC != "") %>% check_date_after_var_before_today("CMENDTC", "CMSTDTC", domain_name = label)

# CM(concomitant_drug、繰り返しシートのためCMSPIDはconcomitant_drug1, concomitant_drug2, ...)
# CMCATが固定値、CMSCAT/CMDOSU/CMDOSFRQ/CMENRFが選択肢の範囲内であること
# (CMDOSU/CMDOSFRQはCMSCAT=="OTHER"なら空欄、CMENRFは任意のため空欄も許容)。
# CMTRT・CMSCAT・CMSTDTCは必須(presence / validate_presence_if: TRT.present?)、CMSTDTCは今日以前であること。
# CMDOSTOT・CMDOSU・CMDOSFRQはCMSCAT!="OTHER"の行だけ必須(validate_presence_if: field21!='OTHER')、CMDOSTOTは数値であること。
# CMSCAT=="OTHER"の行は、flip_flopsにより3項目が表示されないため空欄であること
# CMENDTCはCMENRFが空欄の行だけ必須(validate_presence_if: TRT.present? && ENRF.blank?)・CMSTDTC以降・今日以前であること
suffix <- "_2"
target <- c("CMCAT", "CMSCAT", "CMDOSU", "CMDOSFRQ", "CMENRF")
label <- "CM(concomitant_drug)"
tmp_cm_2 <- cm %>% filter(str_detect(CMSPID, "^concomitant_drug\\d+$"))
tmp_cm_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_cm_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("CM")
tmp_cm_2 %>% check_required_vars(c("CMTRT", "CMSCAT", "CMSTDTC"), domain_name = label)
tmp_cm_2 %>% check_date_before_today("CMSTDTC", domain_name = label)
tmp_cm_2_dose <- tmp_cm_2 %>% filter(CMSCAT != "OTHER")
tmp_cm_2_dose %>% check_required_vars(c("CMDOSTOT", "CMDOSU", "CMDOSFRQ"), domain_name = label)
tmp_cm_2 %>% filter(CMSCAT == "OTHER") %>% check_blank_vars(c("CMDOSTOT", "CMDOSU", "CMDOSFRQ"), domain_name = label)
tmp_cm_2 %>% filter(CMDOSTOT != "") %>% check_numeric_range("CMDOSTOT", min_value = NA, max_value = NA, domain_name = label)
tmp_cm_2 %>% filter(CMENRF == "") %>% check_required_vars("CMENDTC", domain_name = label)
tmp_cm_2 %>% filter(CMENDTC != "") %>% check_date_after_var_before_today("CMENDTC", "CMSTDTC", domain_name = label)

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
cv %>% run_cv_testcd_checks("lab_week_26", "IVS", "_17", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "PW", "_20", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "MNIDEVD", "_13", c(target_cv, "CVLOC"), 0, 199, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "LVFS", "_12", target_cv, 0, 100, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "LVEF", "_11", target_cv, 0, 100, fixed_value_checks_csv_path)
cv %>% filter(CVSPID == "lab_week_26" & CVTESTCD == "LVEF" & CVORRES != "") %>% check_required_vars("CVMETHOD", domain_name = "CV(lab_week_26/LVEF)")
cv %>% run_cv_testcd_checks("lab_week_26", "TMFE", "_14", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "TMFA", "_15", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "TMFDT", "_16", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "TDIES", "_18", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_26", "TDIEL", "_19", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "IVS", "_21", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "PW", "_22", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "MNIDEVD", "_23", c(target_cv, "CVLOC"), 0, 199, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "LVFS", "_24", target_cv, 0, 100, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "LVEF", "_25", target_cv, 0, 100, fixed_value_checks_csv_path)
cv %>% filter(CVSPID == "lab_week_52" & CVTESTCD == "LVEF" & CVORRES != "") %>% check_required_vars("CVMETHOD", domain_name = "CV(lab_week_52/LVEF)")
cv %>% run_cv_testcd_checks("lab_week_52", "TMFE", "_26", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "TMFA", "_27", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "TMFDT", "_28", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "TDIES", "_29", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_week_52", "TDIEL", "_30", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "IVS", "_31", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "PW", "_32", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "MNIDEVD", "_33", c(target_cv, "CVLOC"), 0, 199, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "LVFS", "_34", target_cv, 0, 100, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "LVEF", "_35", target_cv, 0, 100, fixed_value_checks_csv_path)
cv %>% filter(CVSPID == "lab_discon" & CVTESTCD == "LVEF" & CVORRES != "") %>% check_required_vars("CVMETHOD", domain_name = "CV(lab_discon/LVEF)")
cv %>% run_cv_testcd_checks("lab_discon", "TMFE", "_36", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "TMFA", "_37", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "TMFDT", "_38", target_cv, 0, 9999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "TDIES", "_39", target_cv, 0, 999, fixed_value_checks_csv_path)
cv %>% run_cv_testcd_checks("lab_discon", "TDIEL", "_40", target_cv, 0, 999, fixed_value_checks_csv_path)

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

# DA(treatment_week_4、DATESTCD=DISPAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)、DADTCは今日以前であること
suffix <- "_2"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_4/DISPAMT)"
tmp_da_2 <- da %>% filter(DASPID == "treatment_week_4" & DATESTCD == "DISPAMT")
tmp_da_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_2 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_2 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_2 %>% check_date_before_today("DADTC", domain_name = label)

# DA(treatment_week_4、DATESTCD=RETAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)。
# DADTC(返却日)は同じシートのDISPAMTのDADTC(処方日、field6)以降・今日以前であること
suffix <- "_3"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_4/RETAMT)"
tmp_da_3 <- da %>% filter(DASPID == "treatment_week_4" & DATESTCD == "RETAMT")
tmp_da_3 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_3 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_3 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_3 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_3 %>%
  left_join(tmp_da_2 %>% select(USUBJID, DISPAMT_DADTC = DADTC), by = "USUBJID") %>%
  check_date_after_var_before_today("DADTC", "DISPAMT_DADTC", domain_name = label)
# DA(treatment_week_13、DATESTCD=DISPAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)、DADTCは今日以前であること
suffix <- "_4"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_13/DISPAMT)"
tmp_da_4 <- da %>% filter(DASPID == "treatment_week_13" & DATESTCD == "DISPAMT")
tmp_da_4 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_4 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_4 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_4 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_4 %>% check_date_before_today("DADTC", domain_name = label)

# DA(treatment_week_13、DATESTCD=RETAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)。
# DADTC(返却日)は同じシートのDISPAMTのDADTC(処方日、field6)以降・今日以前であること
suffix <- "_5"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_13/RETAMT)"
tmp_da_5 <- da %>% filter(DASPID == "treatment_week_13" & DATESTCD == "RETAMT")
tmp_da_5 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_5 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_5 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_5 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_5 %>%
  left_join(tmp_da_4 %>% select(USUBJID, DISPAMT_DADTC = DADTC), by = "USUBJID") %>%
  check_date_after_var_before_today("DADTC", "DISPAMT_DADTC", domain_name = label)

# DA(treatment_week_26、DATESTCD=DISPAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)、DADTCは今日以前であること
suffix <- "_6"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_26/DISPAMT)"
tmp_da_6 <- da %>% filter(DASPID == "treatment_week_26" & DATESTCD == "DISPAMT")
tmp_da_6 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_6 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_6 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_6 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_6 %>% check_date_before_today("DADTC", domain_name = label)

# DA(treatment_week_26、DATESTCD=RETAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)。
# DADTC(返却日)は同じシートのDISPAMTのDADTC(処方日、field6)以降・今日以前であること
suffix <- "_7"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_26/RETAMT)"
tmp_da_7 <- da %>% filter(DASPID == "treatment_week_26" & DATESTCD == "RETAMT")
tmp_da_7 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_7 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_7 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_7 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_7 %>%
  left_join(tmp_da_6 %>% select(USUBJID, DISPAMT_DADTC = DADTC), by = "USUBJID") %>%
  check_date_after_var_before_today("DADTC", "DISPAMT_DADTC", domain_name = label)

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

# EC(ec、繰り返しシートのためECSPIDはec1, ec2, ...)
# ECTRT/ECMOOD/ECDOSU/ECDOSFRM/ECROUTE/ECPRESPが固定値、ECOCCURが選択肢(Y/N)の範囲内であること。
# ECOCCURは無条件で必須(presence: {})。ECSTDTC・ECENDTCはvalidate_presence_ifの条件が空のため無条件で必須とし、
# ECSTDTCは今日以前、ECENDTCはECSTDTC以降・今日以前であること。
# ECDOSTOTはECOCCUR=="Y"の行だけ必須(validate_presence_if: field13=='Y')・数値であること(範囲指定なし)
suffix <- "_2"
target <- c("ECTRT", "ECMOOD", "ECDOSU", "ECDOSFRM", "ECROUTE", "ECPRESP", "ECOCCUR")
label <- "EC(ec)"
tmp_ec_2 <- ec %>% filter(str_detect(ECSPID, "^ec\\d+$"))
tmp_ec_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ec_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("EC")
tmp_ec_2 %>% check_required_vars(c("ECOCCUR", "ECSTDTC", "ECENDTC"), domain_name = label)
tmp_ec_2 %>% check_date_before_today("ECSTDTC", domain_name = label)
tmp_ec_2 %>% check_date_after_var_before_today("ECENDTC", "ECSTDTC", domain_name = label)
tmp_ec_2_occur <- tmp_ec_2 %>% filter(ECOCCUR == "Y")
tmp_ec_2_occur %>% check_required_vars("ECDOSTOT", domain_name = label)
tmp_ec_2_occur %>% check_numeric_range("ECDOSTOT", min_value = NA, max_value = NA, domain_name = label)



# DA(treatment_week_39、DATESTCD=DISPAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)、DADTCは今日以前であること
suffix <- "_8"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_39/DISPAMT)"
tmp_da_8 <- da %>% filter(DASPID == "treatment_week_39" & DATESTCD == "DISPAMT")
tmp_da_8 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_8 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_8 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_8 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_8 %>% check_date_before_today("DADTC", domain_name = label)

# DA(treatment_week_39、DATESTCD=RETAMT)
# DAORRES・DADTCは無条件で必須(presence: {})。DAORRESは数値であること(範囲指定なし)。
# DADTC(返却日)は同じシートのDISPAMTのDADTC(処方日、field6)以降・今日以前であること
suffix <- "_9"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_39/RETAMT)"
tmp_da_9 <- da %>% filter(DASPID == "treatment_week_39" & DATESTCD == "RETAMT")
tmp_da_9 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_9 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_9 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_9 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_9 %>%
  left_join(tmp_da_8 %>% select(USUBJID, DISPAMT_DADTC = DADTC), by = "USUBJID") %>%
  check_date_after_var_before_today("DADTC", "DISPAMT_DADTC", domain_name = label)

# DA(treatment_week_52、DATESTCD=RETAMT)
# このシートはRETAMTのみ(DISPAMTなし)。DAORRES・DADTCは無条件で必須(presence: {})。
# DAORRESは数値であること(範囲指定なし)、DADTC(返却日)は今日以前であること
suffix <- "_10"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_week_52/RETAMT)"
tmp_da_10 <- da %>% filter(DASPID == "treatment_week_52" & DATESTCD == "RETAMT")
tmp_da_10 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_10 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_10 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_10 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_10 %>% check_date_before_today("DADTC", domain_name = label)

# DA(treatment_discon、DATESTCD=RETAMT)
# このシートはRETAMTのみ(DISPAMTなし)。DAORRES・DADTCは無条件で必須(presence: {})。
# DAORRESは数値であること(範囲指定なし)、DADTC(返却日)は今日以前であること
suffix <- "_11"
target <- c("DATESTCD", "DATEST", "VISITNUM", "DAORRESU")
label <- "DA(treatment_discon/RETAMT)"
tmp_da_11 <- da %>% filter(DASPID == "treatment_discon" & DATESTCD == "RETAMT")
tmp_da_11 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_da_11 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DA")
tmp_da_11 %>% check_required_vars(c("DAORRES", "DADTC"), domain_name = label)
tmp_da_11 %>% check_numeric_range("DAORRES", min_value = NA, max_value = NA, domain_name = label)
tmp_da_11 %>% check_date_before_today("DADTC", domain_name = label)

# DS(discon)
# DSCAT/EPOCHが固定値、DSTERMが選択肢(is_usable)の範囲内であること。
# DSTERM・DSSTDTCは無条件で必須(presence: {})、DSSTDTC(完了／中止日)は今日以前であること
suffix <- "_1"
target <- c("DSCAT", "EPOCH", "DSTERM")
label <- "DS(discon)"
tmp_ds_1 <- ds %>% filter(DSSPID == "discon")
tmp_ds_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ds_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DS")
tmp_ds_1 %>% check_required_vars(c("DSTERM", "DSSTDTC"), domain_name = label)
tmp_ds_1 %>% check_date_before_today("DSSTDTC", domain_name = label)

# DS(allocation)
# JSONにcdisc_sheet_configsが無い(割付シート)。DSCAT/DSTERMが固定値、EPOCHが空欄の固定値
suffix <- "_2"
target <- c("DSCAT", "DSTERM", "EPOCH")
label <- "DS(allocation)"
tmp_ds_2 <- ds %>% filter(DSSPID == "allocation")
tmp_ds_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ds_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DS")
tmp_ds_2 %>% check_date_before_today("DSDTC", domain_name = label)
tmp_ds_2 %>% check_date_before_today("DSSTDTC", domain_name = label)

# DS(withdrawal)
# DSCATが固定値、DSTERM・EPOCHが選択肢(is_usable)の範囲内であること。
# DSTERM・EPOCH・DSSTDTCは無条件で必須(presence: {})、DSSTDTC(完了／中止日)は今日以前であること
suffix <- "_3"
target <- c("DSCAT", "EPOCH", "DSTERM")
label <- "DS(withdrawal)"
tmp_ds_3 <- ds %>% filter(DSSPID == "withdrawal")
tmp_ds_3 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_ds_3 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("DS")
tmp_ds_3 %>% check_required_vars(c("DSTERM", "EPOCH", "DSSTDTC"), domain_name = label)
tmp_ds_3 %>% check_date_before_today("DSSTDTC", domain_name = label)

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
eg %>% run_eg_block_checks("lab_week_26", "EGHRMN", "", "_18", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "PRINTNOS", "", "_19", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "QRSINNOS", "", "_20", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "QTCUNS", "", "_21", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "EGHRMN", "HOLTER CONTINUOUS ECG RECORDING", "_12", target_eg_holter, 0, 400, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "EGHRMAX", "HOLTER CONTINUOUS ECG RECORDING", "_13", target_eg_holter, 0, 500, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "EGHRMIN", "HOLTER CONTINUOUS ECG RECORDING", "_14", target_eg_holter, 0, 300, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "SPRARRC", "HOLTER CONTINUOUS ECG RECORDING", "_15", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "VTARRC", "HOLTER CONTINUOUS ECG RECORDING", "_16", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_26", "CSVTARRY", "HOLTER CONTINUOUS ECG RECORDING", "_17", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
eg %>% run_eg_block_checks("lab_week_26", "AVCOND", "HOLTER CONTINUOUS ECG RECORDING", "_22", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
eg %>% run_eg_block_checks("lab_week_52", "EGHRMN", "", "_23", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "PRINTNOS", "", "_24", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "QRSINNOS", "", "_25", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "QTCUNS", "", "_26", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "EGHRMN", "HOLTER CONTINUOUS ECG RECORDING", "_27", target_eg_holter, 0, 400, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "EGHRMAX", "HOLTER CONTINUOUS ECG RECORDING", "_28", target_eg_holter, 0, 500, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "EGHRMIN", "HOLTER CONTINUOUS ECG RECORDING", "_29", target_eg_holter, 0, 300, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "SPRARRC", "HOLTER CONTINUOUS ECG RECORDING", "_30", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "VTARRC", "HOLTER CONTINUOUS ECG RECORDING", "_31", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_week_52", "CSVTARRY", "HOLTER CONTINUOUS ECG RECORDING", "_32", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
eg %>% run_eg_block_checks("lab_week_52", "AVCOND", "HOLTER CONTINUOUS ECG RECORDING", "_33", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
eg %>% run_eg_block_checks("lab_discon", "EGHRMN", "", "_34", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "PRINTNOS", "", "_35", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "QRSINNOS", "", "_36", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "QTCUNS", "", "_37", target_eg_no_method, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "EGHRMN", "HOLTER CONTINUOUS ECG RECORDING", "_38", target_eg_holter, 0, 400, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "EGHRMAX", "HOLTER CONTINUOUS ECG RECORDING", "_39", target_eg_holter, 0, 500, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "EGHRMIN", "HOLTER CONTINUOUS ECG RECORDING", "_40", target_eg_holter, 0, 300, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "SPRARRC", "HOLTER CONTINUOUS ECG RECORDING", "_41", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "VTARRC", "HOLTER CONTINUOUS ECG RECORDING", "_42", target_eg_holter, NA, NA, fixed_value_checks_csv_path)
eg %>% run_eg_block_checks("lab_discon", "CSVTARRY", "HOLTER CONTINUOUS ECG RECORDING", "_43", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
eg %>% run_eg_block_checks("lab_discon", "AVCOND", "HOLTER CONTINUOUS ECG RECORDING", "_44", target_eg_holter_categorical, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)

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
ft %>% run_ft_block_checks("lab_week_26", "NHPT0101", "DOMINANT HAND", "_35", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_26", "NHPT0103", "DOMINANT HAND", "_36", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_26", "NHPT0104", "DOMINANT HAND", "_37", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_26", "NHPT0101", "NON-DOMINANT HAND", "_38", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_26", "NHPT0103", "NON-DOMINANT HAND", "_39", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_26", "NHPT0104", "NON-DOMINANT HAND", "_40", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0223", "", "_64", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0224", "", "_65", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0225", "", "_66", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0226", "", "_67", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0227", "", "_68", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL02A", "", "_63", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_pul_entry_checks("pul_2_week_26", "PUL0201", "_41", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_26", "PUL0202", "_42", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_26", "PUL0203", "_43", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_26", "PUL0204", "_44", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_26", "PUL0205", "_45", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_26", "PUL0206", "_46", fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0207", "", "_47", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0208", "", "_48", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0209", "", "_49", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0210", "", "_50", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0211", "", "_51", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0212", "", "_52", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0213", "", "_53", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0214", "", "_54", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0215", "", "_55", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0216", "", "_56", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0217", "", "_57", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0218", "", "_58", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0219", "", "_59", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0220", "", "_60", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0221", "", "_61", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_26", "PUL0222", "", "_62", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("lab_week_52", "NHPT0101", "DOMINANT HAND", "_69", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_52", "NHPT0103", "DOMINANT HAND", "_70", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_52", "NHPT0104", "DOMINANT HAND", "_71", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_52", "NHPT0101", "NON-DOMINANT HAND", "_72", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_52", "NHPT0103", "NON-DOMINANT HAND", "_73", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_week_52", "NHPT0104", "NON-DOMINANT HAND", "_74", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0223", "", "_75", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0224", "", "_76", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0225", "", "_77", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0226", "", "_78", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0227", "", "_79", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL02A", "", "_80", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_pul_entry_checks("pul_2_week_52", "PUL0201", "_81", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_52", "PUL0202", "_82", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_52", "PUL0203", "_83", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_52", "PUL0204", "_84", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_52", "PUL0205", "_85", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_week_52", "PUL0206", "_86", fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0207", "", "_87", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0208", "", "_88", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0209", "", "_89", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0210", "", "_90", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0211", "", "_91", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0212", "", "_92", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0213", "", "_93", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0214", "", "_94", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0215", "", "_95", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0216", "", "_96", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0217", "", "_97", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0218", "", "_98", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0219", "", "_99", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0220", "", "_100", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0221", "", "_101", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_week_52", "PUL0222", "", "_102", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("lab_discon", "NHPT0101", "DOMINANT HAND", "_103", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_discon", "NHPT0103", "DOMINANT HAND", "_104", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_discon", "NHPT0104", "DOMINANT HAND", "_105", target_ft_pegs, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_discon", "NHPT0101", "NON-DOMINANT HAND", "_106", target_ft_time, TRUE, 0, 180, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_discon", "NHPT0103", "NON-DOMINANT HAND", "_107", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("lab_discon", "NHPT0104", "NON-DOMINANT HAND", "_108", target_ft_pegs_rep, FALSE, 1, 9, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0223", "", "_109", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0224", "", "_110", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0225", "", "_111", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRESU"), TRUE, NA, NA, fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0226", "", "_112", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0227", "", "_113", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL02A", "", "_114", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_pul_entry_checks("pul_2_discon", "PUL0201", "_115", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_discon", "PUL0202", "_116", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_discon", "PUL0203", "_117", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_discon", "PUL0204", "_118", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_discon", "PUL0205", "_119", fixed_value_checks_csv_path)
ft %>% run_ft_pul_entry_checks("pul_2_discon", "PUL0206", "_120", fixed_value_checks_csv_path)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0207", "", "_121", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0208", "", "_122", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0209", "", "_123", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0210", "", "_124", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0211", "", "_125", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0212", "", "_126", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0213", "", "_127", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0214", "", "_128", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0215", "", "_129", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0216", "", "_130", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0217", "", "_131", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0218", "", "_132", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0219", "", "_133", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0220", "", "_134", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0221", "", "_135", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)
ft %>% run_ft_block_checks("pul_2_discon", "PUL0222", "", "_136", c("FTTEST", "FTCAT", "VISITNUM", "FTSTAT", "FTBLFL", "FTORRES"), TRUE, NA, NA, fixed_value_checks_csv_path, orres_numeric = FALSE)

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
lb %>% run_lb_testcd_checks("lab_week_4", "RBC", "_32", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "HGB", "_33", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "HCT", "_34", target_lb_numeric, 0, 100, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "WBC", "_35", target_lb_numeric, 1000, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "EOS", "_36", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "PLAT", "_37", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "AST", "_38", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "ALT", "_39", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "GGT", "_40", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "ALP", "_41", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "SODIUM", "_42", target_lb_numeric, 100, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "K", "_43", target_lb_numeric, 0, 9, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "CL", "_44", target_lb_numeric, 50, 200, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "UREAN", "_45", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "CREAT", "_46", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "BNPPRONT", "_47", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "TROPONI", "_48", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "PROT", "_49", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "GLUC", "_50", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "OCCBLD", "_51", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "OH8DXG2", "_52", c(target_lb_numeric, "LBREASND"), 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "IGE", "_53", target_lb_numeric, 0, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "CRP", "_54", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_4", "CK", "_55", target_lb_numeric, 0, 200000, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "RBC", "_56", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "HGB", "_57", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "HCT", "_58", target_lb_numeric, 0, 100, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "WBC", "_59", target_lb_numeric, 1000, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "EOS", "_60", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "PLAT", "_61", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "AST", "_62", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "ALT", "_63", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "GGT", "_64", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "ALP", "_65", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "LDH", "_66", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "SODIUM", "_67", target_lb_numeric, 100, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "K", "_68", target_lb_numeric, 0, 9, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "CL", "_69", target_lb_numeric, 50, 200, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "UREAN", "_70", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "CYURIAC", "_71", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "CREAT", "_72", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "BILI", "_73", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "BNPPRONT", "_74", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "TROPONI", "_75", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "ANP", "_76", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "CYSTATC", "_77", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "PROT", "_78", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "GLUC", "_79", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "OCCBLD", "_80", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "OH8DXG2", "_81", c(target_lb_numeric, "LBREASND"), 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "IGE", "_82", target_lb_numeric, 0, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "CRP", "_83", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_13", "CK", "_84", target_lb_numeric, 0, 200000, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "RBC", "_85", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "HGB", "_86", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "HCT", "_87", target_lb_numeric, 0, 100, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "WBC", "_88", target_lb_numeric, 1000, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "EOS", "_89", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "PLAT", "_90", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "AST", "_91", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "ALT", "_92", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "GGT", "_93", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "ALP", "_94", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "LDH", "_95", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "SODIUM", "_96", target_lb_numeric, 100, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "K", "_97", target_lb_numeric, 0, 9, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "CL", "_98", target_lb_numeric, 50, 200, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "UREAN", "_99", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "CYURIAC", "_100", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "CREAT", "_101", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "BILI", "_102", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "BNPPRONT", "_103", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "TROPONI", "_104", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "ANP", "_105", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "CYSTATC", "_106", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "PROT", "_107", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "GLUC", "_108", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "OCCBLD", "_109", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "OH8DXG2", "_110", c(target_lb_numeric, "LBREASND"), 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "PO2", "_111", target_lb_method, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "IGE", "_112", target_lb_numeric, 0, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "CRP", "_113", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "CK", "_114", target_lb_numeric, 0, 200000, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_26", "PCO2", "_115", target_lb_method, 0, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "RBC", "_116", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "HGB", "_117", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "HCT", "_118", target_lb_numeric, 0, 100, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "WBC", "_119", target_lb_numeric, 1000, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "EOS", "_120", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "PLAT", "_121", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "BNPPRONT", "_134", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "TROPONI", "_135", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "CK", "_144", target_lb_numeric, 0, 200000, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "AST", "_122", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "ALT", "_123", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "GGT", "_124", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "ALP", "_125", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "UREAN", "_130", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "CREAT", "_132", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "SODIUM", "_127", target_lb_numeric, 100, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "K", "_128", target_lb_numeric, 0, 9, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "CL", "_129", target_lb_numeric, 50, 200, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "IGE", "_142", target_lb_numeric, 0, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "CRP", "_143", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "ANP", "_136", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "LDH", "_126", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "BILI", "_133", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "CYURIAC", "_131", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "CYSTATC", "_137", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "PROT", "_138", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "GLUC", "_139", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "OCCBLD", "_140", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_39", "OH8DXG2", "_141", c(target_lb_numeric, "LBREASND"), 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "RBC", "_145", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "HGB", "_146", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "HCT", "_147", target_lb_numeric, 0, 100, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "WBC", "_148", target_lb_numeric, 1000, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "EOS", "_149", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "PLAT", "_150", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "BNPPRONT", "_163", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "TROPONI", "_164", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "CK", "_174", target_lb_numeric, 0, 200000, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "AST", "_151", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "ALT", "_152", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "GGT", "_153", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "ALP", "_154", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "UREAN", "_159", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "CREAT", "_161", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "SODIUM", "_156", target_lb_numeric, 100, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "K", "_157", target_lb_numeric, 0, 9, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "CL", "_158", target_lb_numeric, 50, 200, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "IGE", "_172", target_lb_numeric, 0, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "CRP", "_173", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "ANP", "_165", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "LDH", "_155", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "BILI", "_162", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "CYURIAC", "_160", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "CYSTATC", "_166", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "PROT", "_167", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "GLUC", "_168", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "OCCBLD", "_169", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "OH8DXG2", "_170", c(target_lb_numeric, "LBREASND"), 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "PO2", "_171", target_lb_method, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_week_52", "PCO2", "_175", target_lb_method, 0, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "RBC", "_176", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "HGB", "_177", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "HCT", "_178", target_lb_numeric, 0, 100, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "WBC", "_179", target_lb_numeric, 1000, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "EOS", "_180", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "PLAT", "_181", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "BNPPRONT", "_182", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "TROPONI", "_183", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "CK", "_184", target_lb_numeric, 0, 200000, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "AST", "_185", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "ALT", "_186", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "GGT", "_187", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "ALP", "_188", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "UREAN", "_189", target_lb_numeric, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "CREAT", "_190", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "SODIUM", "_191", target_lb_numeric, 100, 199, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "K", "_192", target_lb_numeric, 0, 9, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "CL", "_193", target_lb_numeric, 50, 200, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "IGE", "_194", target_lb_numeric, 0, 99999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "CRP", "_195", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "ANP", "_196", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "LDH", "_197", target_lb_numeric, 0, 9999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "BILI", "_198", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "CYURIAC", "_199", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "CYSTATC", "_200", target_lb_numeric, 0, 99, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "PROT", "_201", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "GLUC", "_202", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "OCCBLD", "_203", target_lb_categorical, NA, NA, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "OH8DXG2", "_204", c(target_lb_numeric, "LBREASND"), 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "PO2", "_205", target_lb_method, 0, 999, fixed_value_checks_csv_path)
lb %>% run_lb_testcd_checks("lab_discon", "PCO2", "_206", target_lb_method, 0, 199, fixed_value_checks_csv_path)

# OH8DXG2のLBREASNDはLBSTATが入っている行だけ必須(validate_presence_if: STAT.present?)
lb %>%
  filter(LBSPID == "lab_day_baseline" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_day_baseline/OH8DXG2)")
lb %>%
  filter(LBSPID == "lab_week_4" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_week_4/OH8DXG2)")
lb %>%
  filter(LBSPID == "lab_week_13" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_week_13/OH8DXG2)")
lb %>%
  filter(LBSPID == "lab_week_26" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_week_26/OH8DXG2)")
lb %>%
  filter(LBSPID == "lab_week_39" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_week_39/OH8DXG2)")
lb %>%
  filter(LBSPID == "lab_week_52" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_week_52/OH8DXG2)")
lb %>%
  filter(LBSPID == "lab_discon" & LBTESTCD == "OH8DXG2" & LBSTAT != "") %>%
  check_required_vars("LBREASND", domain_name = "LB(lab_discon/OH8DXG2)")
# PO2のLBMETHODはLBORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)
lb %>%
  filter(LBSPID == "lab_day_baseline" & LBTESTCD == "PO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_day_baseline/PO2)")
# PCO2のLBMETHODはLBORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)
lb %>%
  filter(LBSPID == "lab_day_baseline" & LBTESTCD == "PCO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_day_baseline/PCO2)")
lb %>%
  filter(LBSPID == "lab_week_26" & LBTESTCD == "PO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_week_26/PO2)")
lb %>%
  filter(LBSPID == "lab_week_26" & LBTESTCD == "PCO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_week_26/PCO2)")
lb %>%
  filter(LBSPID == "lab_week_52" & LBTESTCD == "PO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_week_52/PO2)")
lb %>%
  filter(LBSPID == "lab_week_52" & LBTESTCD == "PCO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_week_52/PCO2)")
lb %>%
  filter(LBSPID == "lab_discon" & LBTESTCD == "PO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_discon/PO2)")
lb %>%
  filter(LBSPID == "lab_discon" & LBTESTCD == "PCO2" & LBORRES != "") %>%
  check_required_vars("LBMETHOD", domain_name = "LB(lab_discon/PCO2)")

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

# MH(mh、繰り返しシートのためMHSPIDはmh1, mh2, ...)
# MHCAT/MHENTPTが固定値、MHENRTPTが選択肢(BEFORE/ONGOING)の範囲内であること。
# MHTERM・MHENRTPTは無条件で必須(presence)。MHTERMはMedDRA入力のため、MedDRA階層の各変数も必須。
# MHPRESP/MHEVDTYP/MHSTDTCはこのシートのcdisc_sheet_configsに無いため常に空欄であること
suffix <- "_2"
target <- c("MHCAT", "MHENTPT", "MHENRTPT")
label <- "MH(mh)"
tmp_mh_2 <- mh %>% filter(str_detect(MHSPID, "^mh\\d+$"))
tmp_mh_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_mh_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("MH")
tmp_mh_2 %>% check_required_vars(
  c(
    "MHTERM", "MHENRTPT",
    "MHLLT", "MHLLTCD", "MHDECOD", "MHPTCD", "MHHLT", "MHHLTCD", "MHHLGT", "MHHLGTCD",
    "MHBODSYS", "MHBDSYCD", "MHSOC", "MHSOCCD"
  ),
  domain_name = label
)
tmp_mh_2 %>% check_blank_vars(c("MHPRESP", "MHEVDTYP", "MHSTDTC"), domain_name = label)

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
mk %>% run_mk_lat_checks("lab_week_26", "RIGHT", "_3", 0, 999, fixed_value_checks_csv_path)
mk %>% run_mk_lat_checks("lab_week_26", "LEFT", "_4", 0, 999, fixed_value_checks_csv_path)
mk %>% run_mk_lat_checks("lab_week_52", "RIGHT", "_5", 0, 999, fixed_value_checks_csv_path)
mk %>% run_mk_lat_checks("lab_week_52", "LEFT", "_6", 0, 999, fixed_value_checks_csv_path)
mk %>% run_mk_lat_checks("lab_discon", "RIGHT", "_7", 0, 999, fixed_value_checks_csv_path)
mk %>% run_mk_lat_checks("lab_discon", "LEFT", "_8", 0, 999, fixed_value_checks_csv_path)

# PR(pr、繰り返しシートのためPRSPIDはpr1, pr2, ...)
# PRTRT/PRPRESPが固定値、PROCCUR/PRSTRF/PRENRFが選択肢の範囲内であること(PRSTRF/PRENRFは任意のため空欄も許容)。
# PROCCURは無条件で必須(presence: {})。
# PRSTDTCはPROCCUR=="Y"かつPRSTRFが空欄の行だけ必須(validate_presence_if: field3=='Y' && STRF.blank?)・今日以前であること。
# PRENDTCはPROCCUR=="Y"かつPRENRFが空欄の行だけ必須(validate_presence_if: field3=='Y' && ENRF.blank?)・今日以前、
# PRSTDTCが入っている行ではPRSTDTC以降であること
suffix <- "_1"
target <- c("PRTRT", "PRPRESP", "PROCCUR", "PRSTRF", "PRENRF")
label <- "PR(pr)"
tmp_pr_1 <- pr %>% filter(str_detect(PRSPID, "^pr\\d+$"))
tmp_pr_1 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_pr_1 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("PR")
tmp_pr_1 %>% check_required_vars("PROCCUR", domain_name = label)
tmp_pr_1 %>% filter(PROCCUR == "Y" & PRSTRF == "") %>% check_required_vars("PRSTDTC", domain_name = label)
tmp_pr_1 %>% filter(PROCCUR == "Y" & PRENRF == "") %>% check_required_vars("PRENDTC", domain_name = label)
tmp_pr_1 %>% filter(PRSTDTC != "") %>% check_date_before_today("PRSTDTC", domain_name = label)
tmp_pr_1 %>% filter(PRENDTC != "") %>% check_date_before_today("PRENDTC", domain_name = label)
tmp_pr_1 %>% filter(PRSTDTC != "" & PRENDTC != "") %>% check_date_after_var_before_today("PRENDTC", "PRSTDTC", domain_name = label)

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
re %>% run_re_block_checks("lab_week_26", "FVC", "mL", "_13", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_26", "FVCPP", "%", "_8", target_re, 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_26", "PEFPP", "L/min", "_14", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_26", "PEFPP", "%", "_9", target_re, 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_26", "AHI", "", "_10", setdiff(target_re, "REORRESU"), 0, 99, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_26", "ODI", "%", "_11", target_re, 0, 100, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_26", "MAOS", "%", "_12", target_re, 0, 100, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_52", "FVC", "mL", "_15", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_52", "FVCPP", "%", "_16", target_re, 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_52", "PEFPP", "L/min", "_17", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_52", "PEFPP", "%", "_18", target_re, 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_52", "AHI", "", "_19", setdiff(target_re, "REORRESU"), 0, 99, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_52", "ODI", "%", "_20", target_re, 0, 100, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_week_52", "MAOS", "%", "_21", target_re, 0, 100, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_discon", "FVC", "mL", "_22", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_discon", "FVCPP", "%", "_23", target_re, 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_discon", "PEFPP", "L/min", "_24", target_re, 0, 9999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_discon", "PEFPP", "%", "_25", target_re, 0, 999, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_discon", "AHI", "", "_26", setdiff(target_re, "REORRESU"), 0, 99, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_discon", "ODI", "%", "_27", target_re, 0, 100, fixed_value_checks_csv_path)
re %>% run_re_block_checks("lab_discon", "MAOS", "%", "_28", target_re, 0, 100, fixed_value_checks_csv_path)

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

# RS(lab_week_52、RSTESTCD=ADL)
# RSSTATがNOT DONEの行はRSORRESが空欄、それ以外の行はRSORRESが必須。
# RSDTCはRSORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
suffix <- "_2"
target <- c("RSTESTCD", "RSTEST", "VISITNUM", "RSSTAT", "RSBLFL")
label <- "RS(lab_week_52/ADL)"
tmp_rs_2 <- rs %>% filter(RSSPID == "lab_week_52")
tmp_rs_2 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_rs_2 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("RS")
tmp_rs_2 %>% filter(RSSTAT == "NOT DONE") %>% check_blank_vars("RSORRES", domain_name = label)
tmp_rs_2 %>% filter(RSSTAT != "NOT DONE") %>% check_required_vars("RSORRES", domain_name = label)
target <- "RSORRES"
tmp_rs_2_orres <- tmp_rs_2 %>% filter(RSORRES != "")
tmp_rs_2_orres %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("RS")
tmp_rs_2_orres %>% check_required_vars("RSDTC", domain_name = label)
tmp_rs_2_orres %>% check_date_before_today("RSDTC", domain_name = label)

# RS(lab_discon、RSTESTCD=ADL)
# RSSTATがNOT DONEの行はRSORRESが空欄、それ以外の行はRSORRESが必須。
# RSDTCはRSORRESが入っている行だけ必須(validate_presence_if: ORRES.present?)・今日以前であること
suffix <- "_3"
target <- c("RSTESTCD", "RSTEST", "VISITNUM", "RSSTAT", "RSBLFL")
label <- "RS(lab_discon/ADL)"
tmp_rs_3 <- rs %>% filter(RSSPID == "lab_discon")
tmp_rs_3 %>% check_not_empty("レコード有無チェック", domain_name = label)
tmp_rs_3 %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("RS")
tmp_rs_3 %>% filter(RSSTAT == "NOT DONE") %>% check_blank_vars("RSORRES", domain_name = label)
tmp_rs_3 %>% filter(RSSTAT != "NOT DONE") %>% check_required_vars("RSORRES", domain_name = label)
target <- "RSORRES"
tmp_rs_3_orres <- tmp_rs_3 %>% filter(RSORRES != "")
tmp_rs_3_orres %>%
  rename_with(~ str_c(.x, suffix), all_of(target)) %>%
  run_target_value_checks("RS")
tmp_rs_3_orres %>% check_required_vars("RSDTC", domain_name = label)
tmp_rs_3_orres %>% check_date_before_today("RSDTC", domain_name = label)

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
vs %>% run_vs_testcd_checks("lab_week_4", "HEIGHT", "_7", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_4", "WEIGHT", "_8", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_4", "SYSBP", "_9", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_4", "DIABP", "_10", 0, 200, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_4", "TEMP", "_11", 20, 45, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_4", "PULSE", "_12", 0, 400, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_13", "SYSBP", "_13", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_13", "DIABP", "_14", 0, 200, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_13", "TEMP", "_15", 20, 45, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_13", "PULSE", "_16", 0, 400, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_13", "HEIGHT", "_17", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_13", "WEIGHT", "_18", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_26", "SYSBP", "_19", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_26", "DIABP", "_20", 0, 200, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_26", "TEMP", "_21", 20, 45, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_26", "PULSE", "_22", 0, 400, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_26", "HEIGHT", "_23", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_26", "WEIGHT", "_24", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_39", "HEIGHT", "_29", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_39", "WEIGHT", "_30", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_39", "SYSBP", "_25", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_39", "DIABP", "_26", 0, 200, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_39", "TEMP", "_27", 20, 45, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_39", "PULSE", "_28", 0, 400, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_52", "HEIGHT", "_35", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_52", "WEIGHT", "_36", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_52", "SYSBP", "_31", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_52", "DIABP", "_32", 0, 200, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_52", "TEMP", "_33", 20, 45, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_week_52", "PULSE", "_34", 0, 400, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_discon", "SYSBP", "_37", 0, 300, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_discon", "DIABP", "_38", 0, 200, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_discon", "TEMP", "_39", 20, 45, fixed_value_checks_csv_path)
vs %>% run_vs_testcd_checks("lab_discon", "PULSE", "_40", 0, 400, fixed_value_checks_csv_path)


# MedDRAのコーディング列(LLT〜SOC)を持つドメインごとに、MedDRAコードが入っているレコードを無作為に1件選び、
# TERM〜SOCの各変数がMedDRA辞書(元データの.asc)から引いた値と一致することを確認する
c(list(AE = ae), other_domains) %>% check_meddra_hierarchy_random(meddra_version = "29.1")

# CMDECODが、CMTRTの入力欄の種類(drug型の固定コード・自由入力、ラジオボタン等)に応じて
# 一般名が入っている、または空欄であることを確認する
cm %>% check_cmdecod_by_field_type(json_path, who_drug_version = "2026 Sep 1")

# 各ドメインの--SEQが、ドメイン全体で1から行数までの通し番号になっていることを確認する
c(list(AE = ae, DS = ds), other_domains) %>% check_seq_sequential()
