# ==============================================================================
# 12_build_cohort.R —— 以 19,395 人为锚，按 ID 左连接各模块，构造原始变量宽表
# ------------------------------------------------------------------------------
# 关键：只做"连接"，不做任何清洗/删除；每一步匹配失败数都写入 merge_audit.csv
# 输出：output/repro/cohort_raw.rds, merge_audit.csv
# ==============================================================================
source("./R/10_setup_repro.R")
MOD <- readRDS(file.path(DIR_OUT,"raw_modules.rds"))
anchor <- readRDS(file.path(DIR_OUT,"cohort_anchor.rds"))

log_msg("\n================ 12. 合并原始模块 ================")
base <- as.data.frame(anchor)
audit <- data.frame()

add_module <- function(base, tag, x) {
  x <- as.data.frame(x)
  # 主键只保留 ID；其余键列丢弃（锚表已有）
  drop <- intersect(c("householdID","communityID"), names(x))
  if (length(drop)) x <- x[, setdiff(names(x), drop), drop=FALSE]
  # 显式重命名与非锚表冲突的变量（merge suffixes 亦可处理，这里先做可追溯标记）
  dup <- setdiff(intersect(names(x), names(base)), "ID")
  if (length(dup)) {
    names(x)[match(dup, names(x))] <- paste0(dup, "_", tag)
    log_msg("  重名列加后缀 (%s): %s", tag, paste(dup, collapse=", "))
  }
  n0 <- nrow(base); n1 <- nrow(x)
  out <- merge(base, x, by="ID", all.x=TRUE, suffixes=c("", paste0("_",tag)))
  # 用锚表 ID 是否出现在模块中判断匹配（merge 后行数不变，故以此为准）
  hit <- base$ID %in% x$ID
  audit <<- rbind(audit, data.frame(
    module=tag, module_rows=n1, rows_before=n0, rows_after=nrow(out),
    matched=sum(hit), unmatched=n0-sum(hit),
    new_columns=ncol(out)-ncol(base), stringsAsFactors=FALSE))
  log_msg("  %-30s 匹配 %5d / %5d (未匹配 %4d) | 列 %d -> %d",
          tag, sum(hit), n0, n0-sum(hit), ncol(base), ncol(out))
  out
}

ORDER <- c(
  "Demographic_Background.dta" = "DEM",
  "Health_Status_and_Functioning.dta" = "HSF",
  "Weights.dta" = "WGT",
  "Work_Retirement.dta" = "WORK",
  "COVID_Module.dta" = "COVID",
  "Individual_Income.dta" = "INC",
  "Exit_Module.dta" = "EXIT",
  "Sample_Infor.dta" = "SAMP"
)
for (f in names(ORDER)) base <- add_module(base, ORDER[[f]], MOD[[f]])

# 模块存在指示（供纳排审计）
for (f in names(ORDER)) {
  tag <- ORDER[[f]]
  base[[paste0("src_",tag)]] <- as.integer(base$ID %in% MOD[[f]]$ID)
}

cat("\n---- 合并审计 ----\n"); print(audit, row.names=FALSE)
write.csv(audit, file.path(DIR_OUT,"merge_audit.csv"), row.names=FALSE)
log_msg("\n最终原始宽表: %d 行 x %d 列 (应恒为 19,395 行)", nrow(base), ncol(base))
stopifnot(nrow(base) == 19395, sum(base$in_gold) == 9841)
saveRDS(base, file.path(DIR_OUT,"cohort_raw.rds"))
log_msg("保存: cohort_raw.rds / merge_audit.csv")
