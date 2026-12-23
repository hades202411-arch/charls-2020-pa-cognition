# ==============================================================================
# run_fresh_cleaning.R —— 一键重跑「数据驱动清洗 v3」
# 在 RStudio 打开 ./CHARLS_Revision.Rproj 后执行：
#   source("R/run_fresh_cleaning.R")
# ==============================================================================
scripts <- c("30_setup_fresh.R", "31_load_modules.R", "32_derive_standard.R",
             "33_qc_missing_dup_outlier.R", "34_exclusion_flow.R",
             "35_final_dataset.R", "36_quality_report.R")
for (s in scripts) {
  cat("\n\n>>> ", s, "\n", sep = "")
  source(file.path("./R", s))
}
cat("\n\n全部完成，输出目录：./output/clean_v3\n")
