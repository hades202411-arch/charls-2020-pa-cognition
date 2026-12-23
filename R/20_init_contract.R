# ==============================================================================
# 20_init_contract.R —— 清洗流水线 v2：契约与 B 类规则初始化
# 起点: CHARLS2020_Merged_Wide.dta (20,180 x 4,213)
# 锚  : Demographic_Background.dta (19,395)
# 输出: output/clean_v2/   （初始化格式.csv 为 UTF-8）
# ==============================================================================
options(stringsAsFactors = FALSE, scipen = 8, width = 170)
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(data.table); library(openxlsx)
  library(jsonlite); library(survey); library(sandwich); library(lmtest)
})

ROOT     <- "."
DIR_DATA <- file.path(ROOT, "data")
DIR_RAW  <- file.path(DIR_DATA, "raw")
DIR_C2   <- file.path(ROOT, "output", "clean_v2")
DIR_IDS  <- file.path(DIR_C2, "ids")
dir.create(DIR_C2, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_IDS, showWarnings = FALSE, recursive = TRUE)

P_WIDE <- file.path(DIR_DATA, "CHARLS2020_Merged_Wide.dta")
P_DEM  <- file.path(DIR_RAW,  "Demographic_Background.dta")
P_L2   <- file.path(DIR_DATA, "wave5_utf8.csv")
P_GOLD <- file.path(DIR_DATA, "health_data.xlsx")

log_msg <- function(...) cat(sprintf(...), "\n", sep = "")
num <- function(x) suppressWarnings(as.numeric(as.character(x)))
TF <- function(x) !is.na(x) & x
z  <- function(x) as.numeric(scale(x))

# UTF-8 写盘：中文 locale 下 write.csv(fileEncoding="UTF-8") 会二次转码并写出 NUL
save_csv <- function(x, f, ...) {
  write.csv(x, f, row.names = FALSE, ...)
  b <- readBin(f, "raw", n = file.info(f)$size)
  if (any(b == as.raw(0))) warning("NUL byte detected in ", f)
  invisible(f)
}
P <- function(...) file.path(DIR_C2, ...)

# ---------------------------------------------------------------- S0 数据契约 ----
contract <- data.frame(
  item = c("source","anchor","entity","grain","primary_key","time_window",
           "exclusion_scheme","target_n","source_of_truth","analysis_variables",
           "covariates","transformation","encoding","workspace"),
  value = c(
    "CHARLS2020_Merged_Wide.dta (20,180 x 4,213)",
    "Demographic_Background.dta 19,395 IDs (_src_DEM=1)",
    "individual respondent", "one row per person, 2020 cross-section",
    "ID (12-digit character, leading zeros preserved)",
    "2020 wave / wave=5",
    "R1-R6 mutually exclusive attribution (semantic codes, NOT headcounts)",
    "not preset; determined by R1-R6, reported against 9,841 and 14,412",
    "Manuscript_Final_Submission_Including author information.docx; health_data.xlsx as gold reference",
    "cognition_score, physical_activity, depression_score, unhealthy_lifestyle_score",
    "age, gender, education_level, marital_status, hukou, hypertension, diabetes, dyslipidemia",
    "z-score of 4 core variables computed within final analytic sample",
    "UTF-8 (no fileEncoding argument)", "repository root (ASCII path recommended)"),
  stringsAsFactors = FALSE)
save_csv(contract, P("00_data_contract.csv"))

# ------------------------------------------------------------- B 类规则契约 ----
rules_b <- data.frame(
  id = paste0("B", 1:7),
  rule = c("量表缺失处理","PA 天花板 563 人","17,940.75 cap 口径","是否使用抽样权重",
           "命名规范与输出格式","年龄双来源优先序","交付形态"),
  adopted = c(
    "认知有效题>=26 掩码；CES-D >=8 题折算(prorated) 与 10 题严格(strict) 并存，主用 prorated",
    "标旗保留 (ceiling_flag)，敏感性分析剔除；主分析不删",
    "主口径 physical_activity = pmin(naive, 17940.75)；另存 pa_ipaq (IPAQ 180 min/day 截断) 做敏感性",
    "主分析不加权；保留 weight / psu 列供加权敏感性 (项目 B 组已算加权 n=8,639 / 444 PSU)",
    "snake_case；输出 .rds + .csv(UTF-8) + .dta",
    "age_L2 (五波融合版) 优先，xrage (2020 宽表) 兜底，保留 age_source",
    "清洗后数据集 + 审计表 + STROBE 流程 + 质量校验报告"),
  basis = c(
    "项目 18_recommended_cleaning.R 已验证默认；严格口径并列以便对照",
    "论文 §2.3 把排除 ceiling reporters 列为敏感性",
    "论文实际口径为人为 cap；B 组重分析证明 IPAQ 标准截断后结论稳健",
    "论文未加权；加权结果作为附加稳健性",
    "项目既有约定；R 中文 locale 写盘需直接写 UTF-8 字节",
    "郭教授已确认'2020 宽表年龄可通过五波融合版补充'；精确一致率 5.63% -> 90.54%",
    "本轮用户指定"),
  stringsAsFactors = FALSE)
save_csv(rules_b, P("00_rules_B_contract.csv"))

log_msg("R %s | 输出目录 %s", R.version.string, DIR_C2)
log_msg("数据契约 %d 条 | B 类规则 %d 条 已写入", nrow(contract), nrow(rules_b))
