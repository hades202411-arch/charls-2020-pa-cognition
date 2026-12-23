# ==============================================================================
# 10_setup_repro.R  ——  RStudio 全流程复现项目：初始化
# ------------------------------------------------------------------------------
# 目的：按论文 (Manuscript_Submission 1.docx) 的变量，从 CHARLS 2020 原始 .dta
#       模块重新做数据清洗与纳排，全过程可审计、可复算。
# 运行方式：在 RStudio 打开 CHARLS_Revision.Rproj 后，source("R/run_all_repro.R")
# ==============================================================================
options(stringsAsFactors = FALSE, scipen = 8, width = 160)
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(data.table); library(openxlsx)
  library(jsonlite); library(survey); library(sandwich); library(lmtest)
  library(boot); library(splines)
})

ROOT      <- "."
DIR_RAW   <- file.path(ROOT, "data", "raw")     # 10 个官方 .dta（ASCII 路径副本）
DIR_DATA  <- file.path(ROOT, "data")            # 已处理数据（用于金标准对照）
DIR_OUT   <- file.path(ROOT, "output", "repro") # 本流水线全部输出
DIR_IDS   <- file.path(DIR_OUT, "ids")          # 每一步被排除者的 ID 清单
dir.create(DIR_OUT, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_IDS, showWarnings = FALSE, recursive = TRUE)

# 金标准：论文分析用的 9841 人（health_data.xlsx）
H <- openxlsx::read.xlsx(file.path(DIR_DATA, "health_data.xlsx"))
H$ID <- as.character(H$ID)
GOLD <- H$ID

# ---------------------------- 审计工具函数 -------------------------------------
AUDIT <- list()

log_msg <- function(...) cat(sprintf(...), "\n", sep = "")

#' 记录一个步骤的样本量变化
log_step <- function(step, label, n_before, cond, dat, paper_n = NA) {
  co <- !is.na(cond) & cond
  n_ex <- sum(co)
  df <- data.frame(
    step = step, criterion = label,
    n_before = n_before, n_excluded = n_ex, n_after = n_before - n_ex,
    paper_n = if (is.na(paper_n)) NA_integer_ else as.integer(paper_n),
    diff_from_paper = if (is.na(paper_n)) NA_integer_ else n_ex - as.integer(paper_n),
    pct_of_before = round(100 * n_ex / n_before, 2),
    stringsAsFactors = FALSE)
  AUDIT[[paste0("step", step)]] <<- df
  log_msg("[STEP %s] %-58s 排除 %5d / %5d  -> 剩余 %5d %s",
          step, label, n_ex, n_before, n_before - n_ex,
          if (is.na(paper_n)) "" else sprintf("(论文 %d, 差 %+d)", paper_n, n_ex - paper_n))
  df
}

#' 保存某一步被排除者的 ID 及判定依据
save_excluded_ids <- function(step, dat, cond, reason_cols = NULL) {
  co <- !is.na(cond) & cond
  d <- dat[co, c("ID", intersect(reason_cols, names(dat))), drop = FALSE]
  d$step <- step
  f <- file.path(DIR_IDS, sprintf("excluded_step%d_ids.csv", step))
  write.csv(d, f, row.names = FALSE)
  log_msg("        -> ID 清单: %s (%d 行)", f, nrow(d))
  invisible(f)
}

num <- function(x) suppressWarnings(as.numeric(as.character(x)))
z  <- function(x) as.numeric(scale(x))

log_msg("R %s | 输出目录 %s | 金标准 n=%d", R.version.string, DIR_OUT, length(GOLD))
