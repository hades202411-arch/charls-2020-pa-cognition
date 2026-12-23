# 一键重现：RStudio 清洗流水线 v2
# 在 RStudio 打开 ./CHARLS_Revision.Rproj 后执行 source("R/run_cleaning_v2.R")
# 起点 CHARLS2020_Merged_Wide.dta (20,180 x 4,213)，锚 Demographic_Background.dta (19,395)
for (f in c("20_init_contract.R","21_load_and_structure.R","22_types_rename_format.R",
            "23_missing_outlier_duplicate.R","24_strobe_exclusion.R",
            "25_final_dataset.R","26_quality_check.R"))
  source(file.path("./R", f))
cat("\n========== 清洗流水线 v2 全部完成 ==========\n")
