# ==============================================================================
# 35_final_dataset.R —— 生成清洗后分析数据集（csv / rds / dta）+ 数据字典 + z 分数
# ==============================================================================
source("./R/30_setup_fresh.R")
log_msg("\n================ 35. 清洗后分析数据集 ================")
d <- readRDS(P3("cohort_final.rds"))
fin <- d[d$keep, , drop = FALSE]

fin$age_group <- cut(fin$age, c(44, 59, 69, 79, Inf), labels = c("45-59","60-69","70-79","80+"))
fin$household_ID <- fin$householdID

KEEP <- c("ID","household_ID","psu","weight",
          "age","age_group","gender","education_level","marital_status","hukou","hukou_bin","rural",
          "hypertension","diabetes","dyslipidemia",
          "cognition_score","cog_orientation","cog_serial7","cog_drawing",
          "cog_immediate","cog_delayed","cog_valid_items","cognition_score_strict",
          "physical_activity","pa_naive_met","pa_met_vigorous","pa_met_moderate","pa_met_walking",
          "physical_activity_level","pa_valid","pa_any_truncated",
          "depression_score","depression_score_strict","cesd_valid_items","depression_level",
          "night_sleep_hours","nap_minutes","total_sleep_hours","sleep_duration_cat",
          "smoking_status","cigarettes_per_day","drinking_status","drink_frequency",
          "unhealthy_lifestyle_score")
fin <- fin[, KEEP]
log_msg("最终分析样本: %d 行 x %d 列", nrow(fin), ncol(fin))

# z 分数（最终样本内）
zc <- c("cognition_score","physical_activity","depression_score","unhealthy_lifestyle_score")
zp <- data.frame()
for (v in zc) {
  x <- num(fin[[v]]); mu <- mean(x); sdv <- sd(x)
  fin[[paste0("z_", v)]] <- (x - mu) / sdv
  zp <- rbind(zp, data.frame(variable = v, mean = round(mu, 4), sd = round(sdv, 4),
                             n = sum(!is.na(x)), stringsAsFactors = FALSE))
}
save_csv(zp, P3("05_zscore_parameters.csv"))
print(zp, row.names = FALSE)

# 数据字典
dic <- data.frame()
for (v in names(fin)) {
  x <- fin[[v]]; xn <- num(x)
  dic <- rbind(dic, data.frame(
    variable = v, class = class(x)[1],
    n_missing = sum(is.na(x)), pct_missing = round(100 * mean(is.na(x)), 2),
    n_unique = length(unique(x[!is.na(x)])),
    min = if (all(is.na(xn))) NA else round(min(xn, na.rm = TRUE), 2),
    max = if (all(is.na(xn))) NA else round(max(xn, na.rm = TRUE), 2),
    role = ifelse(v %in% c("ID","household_ID","psu","weight"), "key / design",
           ifelse(grepl("^z_", v), "z-scored core variable",
           ifelse(v %in% c("cognition_score","physical_activity","depression_score",
                           "unhealthy_lifestyle_score"), "core analysis variable",
           ifelse(v %in% c("age","gender","education_level","marital_status","hukou","rural",
                           "hypertension","diabetes","dyslipidemia"), "covariate",
                  "component / auxiliary")))),
    stringsAsFactors = FALSE))
}
save_csv(dic, P3("05_variable_dictionary.csv"))

# 导出
saveRDS(fin, P3("clean_dataset.rds"))
save_csv(fin, P3("clean_dataset.csv"))
w <- as.data.frame(lapply(fin, function(x) if (is.factor(x)) as.character(x) else x))
haven::write_dta(w, P3("clean_dataset.dta"), version = 15)
log_msg("导出: clean_dataset.csv / .rds / .dta")

# 一行摘要
sum1 <- data.frame(
  item = c("起始(DEM)","年龄<45","记忆病/中风","精神问题","认知无效","PA无效",
           "CES-D无效","协变量缺失","生活方式缺失","最终样本"),
  n = c(nrow(d), sum(d$excl_reason %in% "E1_age", na.rm = TRUE),
        sum(d$excl_reason %in% "E2_brain", na.rm = TRUE),
        sum(d$excl_reason %in% "E3_psych", na.rm = TRUE),
        sum(d$excl_reason %in% "E4_cognition", na.rm = TRUE),
        sum(d$excl_reason %in% "E5_pa", na.rm = TRUE),
        sum(d$excl_reason %in% "E6_depression", na.rm = TRUE),
        sum(d$excl_reason %in% "E7_covariate", na.rm = TRUE),
        sum(d$excl_reason %in% "E8_lifestyle", na.rm = TRUE),
        nrow(fin)), stringsAsFactors = FALSE)
save_csv(sum1, P3("05_sample_summary.csv"))
print(sum1, row.names = FALSE)
