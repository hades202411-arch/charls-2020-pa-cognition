# ==============================================================================
# 30_setup_fresh.R —— 数据驱动清洗 v3：初始化
# 原则：不以论文任何数字/口径为锚；变量定义全部来自 CHARLS 2020 问卷原文、
#       Codebook 与公认量表计分规则（IPAQ-SF / CES-D-10）。
# 起点：./data/raw/ 下 10 个官方 .dta 模块
# 输出：output/clean_v3/
# ==============================================================================
options(stringsAsFactors = FALSE, scipen = 8, width = 170)
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(data.table); library(openxlsx)
})

ROOT     <- "."
DIR_RAW  <- file.path(ROOT, "data", "raw")
DIR_C3   <- file.path(ROOT, "output", "clean_v3")
DIR_IDS3 <- file.path(DIR_C3, "ids")
dir.create(DIR_C3, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_IDS3, showWarnings = FALSE, recursive = TRUE)

log_msg <- function(...) cat(sprintf(...), "\n", sep = "")
num <- function(x) suppressWarnings(as.numeric(as.character(x)))
TF  <- function(x) !is.na(x) & x

# UTF-8 写盘（中文 locale 下 write.csv(fileEncoding="UTF-8") 会二次转码产生 NUL）
save_csv <- function(x, f, ...) {
  write.csv(x, f, row.names = FALSE, ...)
  b <- readBin(f, "raw", n = file.info(f)$size)
  if (any(b == as.raw(0))) warning("NUL byte detected in ", f)
  invisible(f)
}
P3 <- function(...) file.path(DIR_C3, ...)

# ------------------------------------------------------------- 数据契约 ----
contract <- data.frame(
  item = c("data_source","anchor_population","entity","grain","primary_key",
           "time_window","design","inclusion_unit","exclusion_principle",
           "variable_source_of_truth","target_n","workspace"),
  value = c(
    "10 official CHARLS 2020 .dta modules in data/raw",
    "Demographic_Background.dta = 19,395 2020 respondents",
    "individual respondent",
    "one row per person (2020 cross-section)",
    "ID (12-digit character, leading zeros preserved)",
    "2020 wave only (no panel linkage)",
    "cross-sectional, observational, secondary data",
    "all 19,395 2020 respondents",
    "data-driven: target population + outcome validity + complete cases; NO reference to any paper",
    "CHARLS 2020 Questionnaire (version 20231106) + IPAQ-SF + CES-D-10 scoring rules",
    "not preset; determined by the documented rules",
    "repository root (ASCII path recommended)"),
  stringsAsFactors = FALSE)
save_csv(contract, P3("00_data_contract.csv"))

# ------------------------------------------------------- 设计原则（显式） ----
principles <- data.frame(
  id = c("P1","P2","P3","P4","P5","P6","P7","P8"),
  principle = c(
    "不以任何既有论文的样本量、变量口径或结论为锚",
    "变量定义只引用 CHARLS 2020 问卷原文与公认量表规则",
    "先定义分析变量集，再由规则决定最终样本量",
    "缺失分结构性（跳题/未施测）与真实缺失，未施测一律记 NA，绝不记 0 分",
    "排除标准写成「哪道题、什么值、为什么」，逐步可复核",
    "异常值以标志位保留，不静默删除",
    "全流程输出审计表（缺失/重复/异常/类型/命名/校验）",
    "每一步输出 ID 清单，可追溯"),
  applied_in = c("全流程","32/33","34","33","34","33","01-06","34/ids"),
  stringsAsFactors = FALSE)
save_csv(principles, P3("00_design_principles.csv"))
log_msg("30 setup done. output dir: %s", DIR_C3)
