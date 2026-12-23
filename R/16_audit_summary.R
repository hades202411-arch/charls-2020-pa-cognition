# ==============================================================================
# 16_audit_summary.R —— 汇总审计结果与可复算清单
# 输出：audit_summary.json, README_复现说明.md
# ==============================================================================
source("./R/10_setup_repro.R")
rd <- function(f) { p <- file.path(DIR_OUT,f); if (file.exists(p)) read.csv(p, check.names=FALSE, quote="\"") else NULL }
flow <- rd("exclusion_flow.csv"); att <- rd("exclusion_attribution.csv")
va <- rd("variable_construction_audit.csv"); inv <- rd("module_inventory.csv")
cm <- rd("gold_comparison.csv"); br <- rd("step_condition_breakdown.csv")

S <- list(
  generated_at = as.character(Sys.time()),
  r_version = R.version.string,
  starting_cohort = 19395,
  paper_analytic_n = 9841,
  paper_excluded_n = 9554,
  paper_arithmetic_check = 19395 - sum(c(1583,583,847,1045,87,5409)),
  modules = inv,
  exclusion_flow_rebuilt = flow,
  exclusion_attribution_gold = att,
  variable_construction = va,
  gold_confusion = cm,
  step_subcriteria = br,
  outputs = sort(list.files(DIR_OUT, recursive=TRUE))
)
write_json(S, file.path(DIR_OUT,"audit_summary.json"), auto_unbox=TRUE, digits=6, pretty=TRUE)

md <- c(
"# CHARLS 2020 论文变量全流程复现 —— 审计说明", "",
sprintf("生成时间：%s ｜ R：%s", S$generated_at, S$r_version), "",
"## 1. 起点与算术闭合", "",
"- 起点：Demographic_Background.dta 的 19,395 人（论文 2.1 的 19,395 respondents）。",
"- 论文六步排除：1,583 / 583 / 847 / 1,045 / 87 / 5,409，合计 9,554。",
sprintf("- 19395 - 9554 = %d，与 health_data.xlsx 的 9,841 完全一致。", S$paper_arithmetic_check), "",
"## 2. 两条线索", "",
"- **[A] 标准复现线**：把 6 条文字标准翻译为变量级逻辑表达式后严格顺序执行。",
"  见 `exclusion_flow.csv`（每步 n）、`step_condition_breakdown.csv`（每个子条件命中数）、",
"  `ids/excluded_step*_ids.csv`（每步被排除者 ID）。",
"- **[B] 金标准归因线**：以 9,554 名被排除者为全集，按同样优先级互斥归因。",
"  见 `exclusion_attribution.csv` 与 `ids/attributed_exclusions.csv`。",
"  论文未披露变量级编码，故 [A] 无法逐位复现其六个数字；差异如实记录在 `gold_comparison.csv`",
"  与 `ids/rebuild_vs_gold_differences.csv`。", "",
"## 3. 变量重建", "",
"`variable_construction_audit.csv` 逐行给出：变量名、可执行公式、非缺失数、",
"取值范围、与 health_data.xlsx 的精确一致率与相关系数。关键点：", "",
"- `depression_score`：dc016–dc025 各 1–4→0–3，dc020/dc023 反向，10 题齐全才计分。",
"- `physical_activity`：Σ days×minutes×MET（时长档 15/45/180/240 分钟，MET 8/4/3.3），",
"  再取 pmin(·, 17940.75)；上限为人为 cap，非 IPAQ 标准。",
"  `pa_ipaq` 另按 IPAQ 180 分钟/日截断重建，供大修敏感性分析。",
"- `unhealthy_lifestyle_score` = `smoking_level` + `drinking_l` + `sleep`，精确一致率 100%。",
"- `sleep`：|总睡眠时长−7.5| ≤0.5/1.5/2.5 → 0/1/2/3（由 health_data 逐值反推验证）。",
"- `cognition_score`：0–31 口径（定向5+序列7 5+绘画1+即时10+延迟10）未能精确复现，",
"  与论文值相关 0.9304、精确一致 7.2%；长表口径（mental11+cog_word）相关 0.9606。",
"  对应审稿编辑 #12，需在修订稿中明确说明。", "",
"## 4. 代码执行顺序", "",
"在 RStudio 打开 `CHARLS_Revision.Rproj` 后执行 `source(\"R/run_all_repro.R\")`，",
"依次运行 10_setup → 11_read_raw_modules → 12_build_cohort → 13_derive_variables →",
"14_exclusion_flow → 15_final_dataset_and_analysis → 16_audit_summary。", "",
"## 5. 输出清单", "")
md <- c(md, paste0("- `", S$outputs, "`"), "")
writeLines(md, file.path(DIR_OUT,"README_repro_notes.md"), useBytes=TRUE)
log_msg("\n================ 16. 审计汇总完成 ================")
log_msg("保存: audit_summary.json / README_repro_notes.md")
cat("\n输出文件共",length(S$outputs),"个\n")
