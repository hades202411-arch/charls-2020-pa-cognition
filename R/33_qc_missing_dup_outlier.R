# ==============================================================================
# 33_qc_missing_dup_outlier.R —— 缺失 / 重复 / 异常 三查
# 只标记、不删行；输出可复核的审计表
# ==============================================================================
source("./R/30_setup_fresh.R")
log_msg("\n================ 33. 缺失 / 重复 / 异常 ================")
d <- readRDS(P3("cohort_derived.rds")); N <- nrow(d)

ANA <- c("age","gender","education_level","marital_status","hukou","rural",
         "hypertension","dyslipidemia","diabetes",
         "cognition_score","physical_activity","depression_score","unhealthy_lifestyle_score")

# ---------------------------------------------------------------- 1) 缺失 ----
miss <- data.frame(variable = ANA,
                   n_missing = sapply(ANA, function(v) sum(is.na(d[[v]]))),
                   pct_missing = round(100 * sapply(ANA, function(v) mean(is.na(d[[v]]))), 2),
                   stringsAsFactors = FALSE)
miss$type <- ifelse(grepl("cognition|depression", miss$variable),
                    "structural (module not administered in proxy interview) + item missing",
                    "item missing")
save_csv(miss, P3("03_missing_rates.csv"))

# 缺失模式（按 9 个核心分析变量）
MP <- sapply(c("cognition_score","depression_score","physical_activity",
               "unhealthy_lifestyle_score","hypertension"), function(v) is.na(d[[v]]))
pat <- apply(MP, 1, function(x) paste(as.integer(x), collapse = ""))
pattab <- as.data.frame(table(pattern = pat), stringsAsFactors = FALSE)
names(pattab)[2] <- "n"
pattab$pct <- round(100 * pattab$n / N, 2)
pattab <- pattab[order(-pattab$n), ]
pattab$columns <- "cognition|depression|PA|lifestyle|hypertension"
save_csv(pattab, P3("03_missing_patterns.csv"))

# 结构性缺失证据：代理问卷 vs 非代理
if ("proxy_5" %in% names(d)) {
  d$is_proxy <- as.integer(!is.na(d$proxy_5) & d$proxy_5 == 1)
  sm <- data.frame(group = c("proxy interview","self interview"),
                   n = c(sum(d$is_proxy == 1), sum(d$is_proxy == 0)),
                   cognition_missing_pct = round(100 * c(mean(is.na(d$cognition_score[d$is_proxy == 1])),
                                                          mean(is.na(d$cognition_score[d$is_proxy == 0]))), 2),
                   depression_missing_pct = round(100 * c(mean(is.na(d$depression_score[d$is_proxy == 1])),
                                                           mean(is.na(d$depression_score[d$is_proxy == 0]))), 2))
  save_csv(sm, P3("03_missing_by_proxy.csv"))
  log_msg("代理访谈 %d 人；其认知缺失 %.1f%% vs 非代理 %.1f%%",
          sum(d$is_proxy == 1), sm$cognition_missing_pct[1], sm$cognition_missing_pct[2])
}

# ---------------------------------------------------------------- 2) 重复 ----
dup <- data.frame(
  check = c("ID missing","ID duplicated","full-row duplicated (analysis vars)",
            "full-row duplicated (all raw cols)"),
  n = c(sum(is.na(d$ID)), sum(duplicated(d$ID)),
        sum(duplicated(d[, ANA])), sum(duplicated(d))),
  stringsAsFactors = FALSE)
save_csv(dup, P3("03_duplicates.csv"))
print(dup)

# 派生变量间完全重复列
numcols <- sapply(d[, ANA], is.numeric)
nm <- names(d)[numcols]
duppairs <- data.frame()
for (i in 1:(length(nm)-1)) for (j in (i+1):length(nm)) {
  a <- d[[nm[i]]]; b <- d[[nm[j]]]
  if (sum(!is.na(a) & !is.na(b)) > 100 && isTRUE(all.equal(as.numeric(a), as.numeric(b)))) {
    duppairs <- rbind(duppairs, data.frame(v1 = nm[i], v2 = nm[j], stringsAsFactors = FALSE))
  }
}
if (nrow(duppairs) == 0) duppairs <- data.frame(v1 = "-", v2 = "-", stringsAsFactors = FALSE)
save_csv(duppairs, P3("03_duplicate_columns.csv"))

# ------------------------------------------------------------- 3) 特殊码 ----
spec <- data.frame()
add_sp <- function(var, code, n) spec <<- rbind(spec, data.frame(variable = var, code = code,
                                                                  n = n, stringsAsFactors = FALSE))
for (v in c(paste0("dc00",1:5), "dc009", paste0("dc0",16:25))) {
  x <- num(d[[v]])
  add_sp(v, "997 (don't know)", sum(x == 997, na.rm = TRUE))
  add_sp(v, "999 (refused)",  sum(x == 999, na.rm = TRUE))
}
for (v in c("da030","da031")) add_sp(v, "-1", sum(num(d[[v]]) == -1, na.rm = TRUE))
for (k in 1:5) add_sp(paste0("dc007_",k,"_1"), "out of [0,200]",
                      sum(num(d[[paste0("dc007_",k,"_1")]]) < 0 | num(d[[paste0("dc007_",k,"_1")]]) > 200, na.rm = TRUE))
spec <- spec[spec$n > 0, ]
save_csv(spec, P3("03_special_codes.csv"))
log_msg("特殊码记录 %d 行", nrow(spec))

# ------------------------------------------------------------- 4) 范围约束 ----
rc <- data.frame(
  variable = c("age","cognition_score","depression_score","physical_activity",
               "night_sleep_hours","nap_minutes","total_sleep_hours",
               "unhealthy_lifestyle_score","cog_orientation","cog_serial7",
               "cog_immediate","cog_delayed","education_11","ba009","ba011"),
  rule = c("[18,120]","[0,31]","[0,30]","[0, 3*7*180*8*... ] >=0",
           "[0,24]","[0,300]","[0,24]","[0,3]","[0,5]","[0,5]","[0,10]","[0,10]",
           "[1,11]","[1,4]","[1,6]"),
  n_violation = c(
    sum(d$age < 18 | d$age > 120, na.rm = TRUE),
    sum(d$cognition_score < 0 | d$cognition_score > 31, na.rm = TRUE),
    sum(d$depression_score < 0 | d$depression_score > 30, na.rm = TRUE),
    sum(d$physical_activity < 0, na.rm = TRUE),
    sum(d$night_sleep_hours < 0 | d$night_sleep_hours > 24, na.rm = TRUE),
    sum(d$nap_minutes < 0 | d$nap_minutes > 300, na.rm = TRUE),
    sum(d$total_sleep_hours < 0 | d$total_sleep_hours > 24, na.rm = TRUE),
    sum(d$unhealthy_lifestyle_score < 0 | d$unhealthy_lifestyle_score > 3, na.rm = TRUE),
    sum(d$cog_orientation < 0 | d$cog_orientation > 5, na.rm = TRUE),
    sum(d$cog_serial7 < 0 | d$cog_serial7 > 5, na.rm = TRUE),
    sum(d$cog_immediate < 0 | d$cog_immediate > 10, na.rm = TRUE),
    sum(d$cog_delayed < 0 | d$cog_delayed > 10, na.rm = TRUE),
    sum(d$education_11 < 1 | d$education_11 > 11, na.rm = TRUE),
    sum(d$ba009 < 1 | d$ba009 > 4, na.rm = TRUE),
    sum(d$ba011 < 1 | d$ba011 > 6, na.rm = TRUE)),
  stringsAsFactors = FALSE)
save_csv(rc, P3("03_range_constraints.csv"))

# ------------------------------------------------------------- 5) 异常标记 ----
out <- data.frame()
add_out <- function(id, variable, value, rule, action) out <<- rbind(out, data.frame(
  ID = id, variable = variable, value = value, rule = rule, action = action, stringsAsFactors = FALSE))
k <- which(d$age < 45); if (length(k)) add_out(d$ID[k], "age", round(d$age[k],1), "age < 45", "flag for exclusion (E1)")
k <- which(d$age > 100); if (length(k)) add_out(d$ID[k], "age", round(d$age[k],1), "age > 100", "keep, flag")
k <- which(d$total_sleep_hours > 12); if (length(k)) add_out(d$ID[k], "total_sleep_hours", round(d$total_sleep_hours[k],1), ">12 h", "keep, flag")
k <- which(d$nap_minutes > 180); if (length(k)) add_out(d$ID[k], "nap_minutes", d$nap_minutes[k], ">180 min", "keep, flag")
k <- which(d$pa_any_truncated == 1); if (length(k)) add_out(d$ID[k], "physical_activity", round(d$pa_naive_met[k],1), "IPAQ >180 min/day in a domain", "capped at 180 min/day (IPAQ rule)")
k <- which(d$cog_serial7_strict != d$cog_serial7 & d$cognition_score >= 0); if (length(k)) add_out(d$ID[k], "cog_serial7", d$cog_serial7[k], "official vs strict serial-7 scoring differ", "kept; official rule used")
save_csv(out, P3("03_outliers.csv"))
log_msg("异常/标记记录 %d 条", nrow(out))
tab_out <- as.data.frame(table(out$rule), stringsAsFactors = FALSE)
names(tab_out) <- c("rule","n"); save_csv(tab_out, P3("03_outlier_summary.csv"))
print(tab_out)

# 保存带标记队列
d$flag_age_lt45 <- as.integer(d$age < 45)
saveRDS(d, P3("cohort_flagged.rds"))
log_msg("保存 cohort_flagged.rds")
