# ==============================================================================
# 15_final_dataset_and_analysis.R —— 最终分析数据集、描述统计与主模型复核
# 输出：analytic_dataset_gold.csv, analytic_dataset_rebuilt.csv,
#       table1_reproduced.csv, main_models_recheck.csv,
#       supp_included_vs_excluded.csv
# ==============================================================================
source("./R/10_setup_repro.R")
d <- readRDS(file.path(DIR_OUT,"cohort_with_flow.rds"))

log_msg("\n================ 15. 最终数据集与复核 ================")
PAPER_VARS <- c("ID","household_ID","age","gender","education","education_level","age_group",
  "marital_status","hukou","rural","hypertension","diabetes","dyslipidemia",
  "smoking","cigarettes_per_day","smoking_level","drinking","drinking_l","drinking_level",
  "night_sleep_hours","nap_hours","total_sleep_hours","sleep",
  "unhealthy_lifestyle_score","lifestyle_risk_category",
  "physical_activity","physical_activity_level","pa_naive","pa_ipaq",
  "depression_score","depression_level","cognition_score_rebuilt","cognition_score_csv31",
  "cognition21","cognition_level","weight","psu")
PAPER_VARS <- intersect(PAPER_VARS, names(d))

# 论文口径的认知/抑郁值（用于与重建值并排核对）
g <- H[match(d$ID,H$ID), c("cognition_score","depression_score","physical_activity",
                           "unhealthy_lifestyle_score","cognition_level")]
names(g) <- paste0("gold_", names(g))

G <- cbind(d[d$in_gold, PAPER_VARS], g[d$in_gold, ])
R <- cbind(d[d$rebuilt_keep, PAPER_VARS], g[d$rebuilt_keep, ])
write.csv(G, file.path(DIR_OUT,"analytic_dataset_gold.csv"), row.names=FALSE)
write.csv(R, file.path(DIR_OUT,"analytic_dataset_rebuilt.csv"), row.names=FALSE)
log_msg("最终数据集: 金标准口径 %d 人 | 标准复现口径 %d 人", nrow(G), nrow(R))

# ---------------------------------------------------------------- Table 1 ----
log_msg("\n---- Table 1 复核（金标准口径） ----")
cat(sprintf("年龄 %.2f ± %.2f | 抑郁 %.2f ± %.2f | 认知 %.2f ± %.2f | PA %.2f ± %.2f\n",
    mean(G$age),sd(G$age),mean(G$gold_depression_score),sd(G$gold_depression_score),
    mean(G$gold_cognition_score),sd(G$gold_cognition_score),
    mean(G$gold_physical_activity),sd(G$gold_physical_activity)))
t1 <- data.frame(
  variable=c("N","Age mean (SD)","Depression mean (SD)","Cognition mean (SD)",
             "Physical activity mean (SD)","Unhealthy lifestyle mean (SD)",
             "Female n (%)","Agricultural hukou n (%)","Married n (%)",
             "Low education n (%)","Medium education n (%)","High education n (%)",
             "PA Low n (%)","PA Moderate n (%)","PA High n (%)"),
  value=c(nrow(G),
    sprintf("%.2f (%.2f)",mean(G$age),sd(G$age)),
    sprintf("%.2f (%.2f)",mean(G$gold_depression_score),sd(G$gold_depression_score)),
    sprintf("%.2f (%.2f)",mean(G$gold_cognition_score),sd(G$gold_cognition_score)),
    sprintf("%.2f (%.2f)",mean(G$gold_physical_activity),sd(G$gold_physical_activity)),
    sprintf("%.2f (%.2f)",mean(G$gold_unhealthy_lifestyle_score),sd(G$gold_unhealthy_lifestyle_score)),
    sprintf("%d (%.1f%%)",sum(G$gender=="Female",na.rm=TRUE),100*mean(G$gender=="Female",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$hukou=="Agricultural",na.rm=TRUE),100*mean(G$hukou=="Agricultural",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$marital_status=="Married",na.rm=TRUE),100*mean(G$marital_status=="Married",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$education_level=="Low",na.rm=TRUE),100*mean(G$education_level=="Low",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$education_level=="Medium",na.rm=TRUE),100*mean(G$education_level=="Medium",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$education_level=="High",na.rm=TRUE),100*mean(G$education_level=="High",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$physical_activity_level=="Low",na.rm=TRUE),100*mean(G$physical_activity_level=="Low",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$physical_activity_level=="Moderate",na.rm=TRUE),100*mean(G$physical_activity_level=="Moderate",na.rm=TRUE)),
    sprintf("%d (%.1f%%)",sum(G$physical_activity_level=="High",na.rm=TRUE),100*mean(G$physical_activity_level=="High",na.rm=TRUE))),
  stringsAsFactors=FALSE)
print(t1,row.names=FALSE)
write.csv(t1,file.path(DIR_OUT,"table1_reproduced.csv"),row.names=FALSE)

# ------------------------------------------------------------- 主模型复核 ----
A <- G
A$male <- as.integer(A$gender=="Male"); A$married <- as.integer(A$marital_status=="Married")
# 主模型复核用论文金标准的 hukou 二分（重建口径见 variable_construction_audit.csv）
A$agri <- as.integer(H$hukou[match(A$ID,H$ID)]=="Agricultural")
A$edu_med <- as.integer(A$education_level=="Medium"); A$edu_high <- as.integer(A$education_level=="High")
A$htn <- as.integer(A$hypertension=="Yes"); A$dm <- as.integer(A$diabetes=="Yes")
A$dys <- as.integer(A$dyslipidemia=="Yes")
COV <- c("age","male","married","agri","edu_med","edu_high","htn","dm","dys")
A$COG_z <- z(A$gold_cognition_score); A$DEP_z <- z(A$gold_depression_score)
A$UL_z  <- z(A$gold_unhealthy_lifestyle_score)
A$PA_z  <- z(A$gold_physical_activity); A$PArep_z <- z(A$physical_activity)
A$PAipaq_z <- z(A$pa_ipaq)
fit <- function(y,xs) lm(as.formula(paste(y,"~",paste(xs,collapse="+"))), data=A)
res <- data.frame()
for (x in c("PA_z","PArep_z","PAipaq_z","UL_z")) {
  m <- fit("COG_z", c(x,COV)); cf <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  res <- rbind(res,data.frame(model=x,beta=cf[x,"Estimate"],lo=ci[x,1],hi=ci[x,2],
      p=cf[x,"Pr(>|t|)"],R2=summary(m)$r.squared,n=nobs(m),stringsAsFactors=FALSE))
}
cat("\n---- 主模型复核 (因变量: 认知 z 分数) ----\n"); print(res,row.names=FALSE)
write.csv(res,file.path(DIR_OUT,"main_models_recheck.csv"),row.names=FALSE)

# ------------------------------------------------- 纳入 vs 排除（编辑 #8）----
cmpv <- c("age","gender","education_level","hukou","marital_status","hypertension",
          "diabetes","dyslipidemia","L2_stroke","L2_memory_disease","L2_cancer","L2_heart",
          "depression_score","cognition21","physical_activity","unhealthy_lifestyle_score")
out <- data.frame()
for (v in cmpv) {
  x <- d[[v]]; inc <- d$in_gold
  if (is.numeric(x) || !all(is.na(num(x)))) {
    xn <- num(x); a <- xn[inc]; b <- xn[!inc]
    tt <- suppressWarnings(t.test(a,b))
    out <- rbind(out,data.frame(variable=v,
      included=sprintf("%.2f (%.2f)",mean(a,na.rm=TRUE),sd(a,na.rm=TRUE)),
      excluded=sprintf("%.2f (%.2f)",mean(b,na.rm=TRUE),sd(b,na.rm=TRUE)),
      p=sprintf("%.3g",tt$p.value),stringsAsFactors=FALSE))
  } else {
    tb <- table(factor(as.character(x),exclude=NULL),inc)
    p <- tryCatch(chisq.test(tb[,c("FALSE","TRUE"),drop=FALSE])$p.value,error=function(e) NA)
    out <- rbind(out,data.frame(variable=v,
      included=paste(sprintf("%s:%.1f%%",rownames(tb),100*tb[,2]/sum(tb[,2])),collapse="; "),
      excluded=paste(sprintf("%s:%.1f%%",rownames(tb),100*tb[,1]/sum(tb[,1])),collapse="; "),
      p=sprintf("%.3g",p),stringsAsFactors=FALSE))
  }
}
write.csv(out,file.path(DIR_OUT,"supp_included_vs_excluded.csv"),row.names=FALSE)
cat("\n---- 纳入 vs 排除比较（已写入 supp_included_vs_excluded.csv）----\n")
print(head(out,8),row.names=FALSE)
log_msg("\n保存: analytic_dataset_*.csv / table1_reproduced.csv / main_models_recheck.csv / supp_included_vs_excluded.csv")
