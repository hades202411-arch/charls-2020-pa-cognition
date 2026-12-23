# ==============================================================================
# 23_missing_outlier_duplicate.R —— S2 缺失值 / S3 重复值 / S4 异常值
# 本脚本只做"标记与审计"，不删除任何行（排除统一放到 24 脚本 STROBE 流程）
# ==============================================================================
source("./R/20_init_contract.R")
log_msg("\n================ S2/S3/S4 缺失、重复、异常值审计 ================")
d <- readRDS(P("cohort_typed.rds")); N <- nrow(d); G <- d$in_gold == 1
CAP <- 17940.75

# --------------------------------------------------------------- S3 重复值 ----
dup <- data.frame(
  check = c("primary key ID unique", "duplicate ID rows", "exact duplicate rows",
            "duplicate rows ignoring ID", "householdID one-to-many", "communityID (PSU) count"),
  value = c(length(unique(d$ID)), sum(duplicated(d$ID)),
            sum(duplicated(d)), sum(duplicated(d[, setdiff(names(d),"ID")])),
            sum(duplicated(d$householdID)), length(unique(d$psu))),
  expected = c(N, 0, 0, 0, NA, NA), stringsAsFactors = FALSE)
dup$status <- ifelse(is.na(dup$expected), "info",
              ifelse(dup$value == dup$expected, "PASS", "FAIL"))
save_csv(dup, P("03_duplicate_check.csv"))
print(dup, row.names=FALSE)

# 冗余 / 同概念列：指定唯一分析主列，其余标为派生或冗余
red <- data.frame(
  concept = c("每日吸烟支数","吸烟风险等级","饮酒频次等级","饮酒等级标签",
              "年龄","认知结局","CES-D 得分","PA MET","抑郁分级"),
  primary_column = c("cigarettes_per_day","smoking_level","drinking_l","drinking_level",
                     "age","cognition_score","cesd_score_prorated","physical_activity","depression_level"),
  redundant_or_derived = c("(wide table has no second cig column)","smoking (Yes/No)",
    "drink_freq, drinking (Yes/No)","(label of drinking_l)","age_group, age_wide, age_L2, age_source",
    "cognition_score_rebuilt, cognition_score_csv31, cognition21",
    "depression_score, cesd_score_strict, cesd_valid_items",
    "pa_naive, pa_ipaq, physical_activity_level", "(label of depression_score)"),
  decision = c("keep","keep primary; smoking kept as raw indicator",
    "keep primary; others as raw/audit","derived label only","keep age + age_source for traceability",
    "keep masked primary; others as sensitivity contrasts",
    "keep prorated (B1); strict as parallel口径",
    "keep cap primary (B3); pa_ipaq as sensitivity","derived label only"),
  stringsAsFactors = FALSE)
save_csv(red, P("03_redundant_columns.csv"))

# --------------------------------------------------------------- S2 缺失值 ----
OUTCOME <- "cognition_score"; EXPOSURE <- "physical_activity"
MEDIATOR <- "cesd_score_prorated"
COV <- c("age","gender","education_level","marital_status","hukou",
         "hypertension","diabetes","dyslipidemia")
CORE <- c(OUTCOME, EXPOSURE, MEDIATOR, "unhealthy_lifestyle_score")

d$cog_valid_items <- as.integer(d$cog_valid_items)
d$pa_valid <- as.integer(!is.na(d$physical_activity) & !is.na(d$pa_naive))
d$lifestyle_valid <- as.integer(!is.na(d$unhealthy_lifestyle_score))
d$cov_valid <- as.integer(Reduce(`&`, lapply(COV, function(v) !is.na(d[[v]]))))
d$sleep_valid <- as.integer(!is.na(d$sleep))
d$smoking_valid <- as.integer(!is.na(d$smoking_level))
d$drinking_valid <- as.integer(!is.na(d$drinking_l))
d$cesd_valid_items <- as.integer(d$cesd_valid_items)

mr <- data.frame()
for (v in unique(c(CORE, COV, "depression_score","cesd_score_strict",
                   "cognition_score_rebuilt","cognition_score_csv31","pa_ipaq","weight"))) {
  x <- d[[v]]
  mr <- rbind(mr, data.frame(variable=v, class=paste(class(x),collapse="/"),
    n_nonmissing=sum(!is.na(x)), n_missing=sum(is.na(x)),
    pct_missing=round(100*mean(is.na(x)),2),
    n_missing_in_gold=sum(is.na(x) & G),
    interpretation=ifelse(mean(is.na(x))>0.10,
      "mostly structural skip / not administered","plausible item nonresponse"),
    stringsAsFactors=FALSE))
}
save_csv(mr, P("03_missing_rates.csv"))

pat <- data.frame()
for (p in c("cog_valid_items<26","cesd_valid_items<8","cesd_valid_items<10",
            "!pa_valid","!lifestyle_valid","!sleep_valid","!cov_valid")) {
  v <- switch(p,
    "cog_valid_items<26"=d$cog_valid_items<26,
    "cesd_valid_items<8"=d$cesd_valid_items<8,
    "cesd_valid_items<10"=d$cesd_valid_items<10,
    "!pa_valid"=d$pa_valid==0, "!lifestyle_valid"=d$lifestyle_valid==0,
    "!sleep_valid"=d$sleep_valid==0, "!cov_valid"=d$cov_valid==0)
  pat <- rbind(pat, data.frame(pattern=p, n_flagged=sum(v,na.rm=TRUE),
    n_gold_included=sum(v & G, na.rm=TRUE), pct=round(100*sum(v,na.rm=TRUE)/N,2),
    interpretation=ifelse(sum(v,na.rm=TRUE)>N*0.1,
      "mostly structural skip / not administered","plausible item nonresponse"),
    stringsAsFactors=FALSE))
}
save_csv(pat, P("03_missing_patterns.csv"))
cat("\n---- 缺失模式（结构性 vs 真实）----\n"); print(pat, row.names=FALSE)

# 特殊码审计：原始题中的 997/999/8/9 与 NA
raw_items <- grep("^(ba|da|dc|xr|zr)", names(d), value=TRUE)
sp <- data.frame()
for (v in raw_items) {
  x <- num(d[[v]])
  if (all(is.na(x))) next
  n997 <- sum(x==997,na.rm=TRUE); n999 <- sum(x==999,na.rm=TRUE)
  n8 <- sum(x==8,na.rm=TRUE); n9 <- sum(x==9,na.rm=TRUE)
  if (n997+n999+n8+n9 > 0)
    sp <- rbind(sp, data.frame(column=v, n_997=n997, n_999=n999, n_8=n8, n_9=n9,
      n_na=sum(is.na(x)), stringsAsFactors=FALSE))
}
save_csv(sp, P("03_special_codes.csv"))
log_msg("特殊码出现于 %d 个原始题（详见 03_special_codes.csv）", nrow(sp))

# --------------------------------------------------------------- S4 异常值 ----
CONS <- data.frame(variable=c("age","cognition_score","physical_activity","pa_ipaq",
    "cesd_score_prorated","depression_score","unhealthy_lifestyle_score",
    "smoking_level","drinking_l","sleep","night_sleep_hours","nap_hours",
    "total_sleep_hours","cog_valid_items","cesd_valid_items"),
  lower=c(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0),
  upper=c(120,31,17940.75,19278,30,30,9,3,3,3,24,24,24,31,10),
  stringsAsFactors=FALSE)
CONS$n_violation <- as.integer(sapply(seq_len(nrow(CONS)), function(i) {
  x <- num(d[[CONS$variable[i]]]); sum(!is.na(x) & (x < CONS$lower[i] | x > CONS$upper[i])) }))
CONS$status <- ifelse(CONS$n_violation==0,"PASS","FAIL")
save_csv(CONS, P("03_range_constraints.csv"))

out <- data.frame()
add_out <- function(var, cond, rule, action) {
  k <- which(TF(cond))
  if (!length(k)) return(invisible(NULL))
  x <- num(d[[var]])[k]
  out <<- rbind(out, data.frame(ID=d$ID[k], variable=var,
    value=round(x,3), rule=rule, action=action,
    in_gold=as.integer(G[k]), stringsAsFactors=FALSE))
}
add_out("age", d$age<45 | d$age>100, "age outside 45-100 (cohort target / implausible)","flag -> R1 exclusion")
add_out("physical_activity", d$ceiling_flag==1, "identical maximum MET 17940.75 (B2 ceiling)","flag, keep (sensitivity excludes)")
add_out("total_sleep_hours", d$total_sleep_hours>16, "total sleep >16 h/day","flag, keep (self-report)")
add_out("cognition_score", d$cog_valid_items<26, "<26 valid cognition items (B1)","set NA -> R5 exclusion")
add_out("cesd_score_prorated", d$cesd_valid_items<8, "<8 valid CES-D items (B1)","set NA -> R6 exclusion")
# 逻辑矛盾：分级与数值一致性
lv <- as.character(d$physical_activity_level)
add_out("physical_activity_level",
  (!is.na(d$physical_activity) & lv=="Low" & d$physical_activity>=600) |
  (!is.na(d$physical_activity) & lv=="High" & d$physical_activity<3000),
  "PA category inconsistent with MET value","set NA")
add_out("unhealthy_lifestyle_score",
  d$smoking_level+d$drinking_l+d$sleep != d$unhealthy_lifestyle_score,
  "lifestyle score != sum of 3 components","investigate")
# 统计法辅助（IQR 1.5x / |z|>3.5）仅对 4 核心变量标旗，不改变数值
for (v in CORE) {
  x <- num(d[[v]]); q <- quantile(x, c(.25,.75), na.rm=TRUE)
  iqr <- q[2]-q[1]; lo <- q[1]-1.5*iqr; hi <- q[2]+1.5*iqr
  add_out(v, x<lo | x>hi, "IQR 1.5x rule (distributional flag)","flag only, keep")
  zx <- abs((x-mean(x,na.rm=TRUE))/sd(x,na.rm=TRUE))
  add_out(v, zx>3.5, "|z|>3.5 (distributional flag)","flag only, keep")
}
save_csv(out, P("03_outliers.csv"))
log_msg("异常值/标记记录 %d 条，涉及 %d 人；硬约束 FAIL %d 项",
        nrow(out), length(unique(out$ID)), sum(CONS$status=="FAIL"))

saveRDS(d, P("cohort_flagged.rds"))
log_msg("保存 cohort_flagged.rds (%d 行 x %d 列)；未删除任何行", nrow(d), ncol(d))
