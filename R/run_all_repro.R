# ==============================================================================
# run_all_repro.R —— 一键运行：从原始 .dta 到最终分析数据集的全流程
# 在 RStudio 中打开 CHARLS_Revision.Rproj 后执行：source("R/run_all_repro.R")
# ==============================================================================
ROOT <- "."
SCRIPTS <- c("10_setup_repro.R","11_read_raw_modules.R","12_build_cohort.R",
             "13_derive_variables.R","14_exclusion_flow.R",
             "15_final_dataset_and_analysis.R","16_audit_summary.R")
t0 <- Sys.time()
for (s in SCRIPTS) {
  cat("\n\n############################################################################\n")
  cat("### RUN", s, "\n")
  cat("############################################################################\n")
  source(file.path(ROOT,"R",s), echo=FALSE)
}
cat(sprintf("\n\n全部完成，用时 %.1f 秒。输出目录：%s/output/repro\n",
            as.numeric(difftime(Sys.time(),t0,units="secs")), ROOT))
