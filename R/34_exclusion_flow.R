# ==============================================================================
# 34_exclusion_flow.R —— 数据驱动的顺序排除 E1-E8 + STROBE 流程 + 逐步 ID 清单
# 规则全部来自「目标人群 / 结局有效性 / 暴露与协变量完整」三类理由，
# 不引用任何论文数字，也不按人数倒推条件。
# ==============================================================================
source("./R/30_setup_fresh.R")
log_msg("\n================ 34. 顺序排除流程 E1-E8 ================")
d <- readRDS(P3("cohort_flagged.rds")); N <- nrow(d)

rules <- list(
  E1_age = list("age < 45" = TF(d$age < 45), "age missing" = is.na(d$age)),
  E2_brain = list("self-reported memory-related disease" = TF(d$memory_disease == "Yes"),
                  "self-reported stroke" = TF(d$stroke == "Yes")),
  E3_psych = list("self-reported psychiatric/emotional problem" = TF(d$psychiatric == "Yes")),
  E4_cognition = list("cognition core 26 items incomplete / not assessed" = d$cog_core_complete == 0),
  E5_pa = list("physical activity invalid" = d$pa_valid == 0),
  E6_depression = list("CES-D valid items < 8" = TF(d$cesd_valid_items < 8)),
  E7_covariate = list("covariate missing" = is.na(d$gender) | is.na(d$education_level) |
                        is.na(d$marital_status) | is.na(d$hukou) | is.na(d$rural) |
                        is.na(d$hypertension) | is.na(d$dyslipidemia) | is.na(d$diabetes)),
  E8_lifestyle = list("lifestyle components missing" = is.na(d$unhealthy_lifestyle_score))
)
lbl <- c(
  E1_age = "Target population: aged 45 years or older",
  E2_brain = "Prevalent organic brain disease (memory-related disease or stroke)",
  E3_psych = "Prevalent psychiatric / emotional problems",
  E4_cognition = "Cognitive battery not validly assessed (core 26 items incomplete, incl. proxy interview)",
  E5_pa = "Physical activity exposure invalid (IPAQ items incomplete)",
  E6_depression = "Depression (CES-D-10) invalid: fewer than 8 of 10 items",
  E7_covariate = "Covariates missing",
  E8_lifestyle = "Lifestyle score incomplete (smoking / drinking / sleep)")

avail <- rep(TRUE, N); reason <- rep(NA_character_, N); hit <- rep(NA_character_, N)
flow <- data.frame(); breakdown <- data.frame()
for (r in names(rules)) {
  sel <- which(avail & Reduce(`|`, rules[[r]])); nb <- sum(avail)
  reason[sel] <- r
  for (nm in names(rules[[r]])) {
    k <- sel[TF(rules[[r]][[nm]])[sel]]
    k <- k[is.na(hit[k])]; hit[k] <- nm
  }
  # 无顺序约束下该规则单独命中数
  for (nm in names(rules[[r]])) {
    p <- TF(rules[[r]][[nm]])
    breakdown <- rbind(breakdown, data.frame(rule = r, condition = nm,
                       n_hit_overall = sum(p), n_attributed = sum(reason == r & hit == nm, na.rm = TRUE),
                       stringsAsFactors = FALSE))
  }
  flow <- rbind(flow, data.frame(step = which(names(rules) == r), rule = r, criterion = lbl[r],
                                  executable_definition = paste(names(rules[[r]]), collapse = " | "),
                                  n_before = nb, n_excluded = length(sel),
                                  n_after = nb - length(sel),
                                  pct_of_before = round(100 * length(sel) / nb, 2),
                                  stringsAsFactors = FALSE))
  log_msg("[%s] %-70s 排除 %5d / %5d -> %5d",
          r, lbl[r], length(sel), nb, nb - length(sel))
  if (length(sel)) {
    dd <- d[sel, c("ID","age","gender","education_level","cognition_score","cog_core_complete",
                   "physical_activity","depression_score","unhealthy_lifestyle_score")]
    dd$rule <- rep(r, nrow(dd)); dd$hit_condition <- hit[sel]
    save_csv(dd, file.path(DIR_IDS3, paste0("excluded_", r, "_ids.csv")))
  }
  avail[sel] <- FALSE
}
d$excl_reason <- reason; d$excl_hit <- hit; d$keep <- avail
save_csv(flow, P3("04_exclusion_flow.csv"))
print(flow[, c("step","rule","n_before","n_excluded","n_after")], row.names = FALSE)
save_csv(breakdown, P3("04_condition_breakdown.csv"))

att <- data.frame(rule = names(rules), criterion = lbl[names(rules)],
                  n_attributed = as.integer(sapply(names(rules), function(r) sum(reason == r, na.rm = TRUE))),
                  stringsAsFactors = FALSE)
att$pct_of_excluded <- round(100 * att$n_attributed / sum(!avail), 2)
save_csv(att, P3("04_exclusion_attribution.csv"))
print(att, row.names = FALSE)

# 未被任何规则排除的人 = 最终分析样本
log_msg("起点 %d -> 排除 %d -> 最终分析样本 %d (%.1f%%)",
        N, sum(!avail), sum(avail), 100 * sum(avail) / N)
log_msg("其中年龄>=45: %d; 认知有效: %d; CES-D>=8: %d; PA有效: %d",
        sum(avail & d$age >= 45), sum(avail & !is.na(d$cognition_score)),
        sum(avail & !is.na(d$depression_score)), sum(avail & !is.na(d$physical_activity)))

saveRDS(d, P3("cohort_final.rds"))
