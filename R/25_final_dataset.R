# ==============================================================================
# 25_final_dataset.R —— 清洗后数据集（.rds / .csv UTF-8 / .dta）+ 变量字典 + z-score
# z-score 在最终分析样本内计算（论文 §2.3）
# ==============================================================================
source("./R/20_init_contract.R")
log_msg("\n================ S8a 清洗后数据集 ================")
d <- readRDS(P("cohort_final.rds"))
fin <- d[d$keep, , drop=FALSE]
log_msg("最终分析样本: %d 行 (起点宽表 20,180 -> DEM 锚 19,395 -> 清洗后 %d)", nrow(fin), nrow(fin))

PV <- c("ID","household_ID","age","age_source","age_group","gender","education","education_level",
 "marital_status","hukou","rural","hypertension","diabetes","dyslipidemia",
 "cognition_score","cognition_score_rebuilt","cognition_score_csv31","cognition21","cog_valid_items",
 "physical_activity","pa_naive","pa_ipaq","physical_activity_level","ceiling_flag",
 "depression_score","cesd_score_prorated","cesd_score_strict","cesd_valid_items","depression_level",
 "smoking_level","drinking_l","sleep","night_sleep_hours","nap_hours","total_sleep_hours",
 "unhealthy_lifestyle_score","lifestyle_risk_category","weight","psu",
 "cog_valid_items","cesd_valid_items","pa_valid","lifestyle_valid","cov_valid",
 "in_gold","rec_reason","rec_hit")
PV <- unique(PV); PV <- intersect(PV, names(fin))
fin <- fin[, PV]

# 金标准对照（不参与建模，仅用于校验）
H <- read.xlsx(P_GOLD); H$ID <- as.character(H$ID)
g <- H[match(fin$ID,H$ID), c("cognition_score","depression_score","physical_activity","unhealthy_lifestyle_score")]
names(g) <- paste0("gold_",names(g))
fin <- cbind(fin, g)

# z-score：4 个核心变量，样本内标准化（论文 §2.3）
ZC <- c("cognition_score","physical_activity","cesd_score_prorated","unhealthy_lifestyle_score")
zp <- data.frame()
for (v in ZC) {
  x <- num(fin[[v]])
  mu <- mean(x); sdv <- sd(x)
  fin[[paste0("z_",v)]] <- (x-mu)/sdv
  zp <- rbind(zp, data.frame(variable=v, mean=round(mu,4), sd=round(sdv,4),
    n=sum(!is.na(x)), stringsAsFactors=FALSE))
}
save_csv(zp, P("05_zscore_parameters.csv"))
cat("\n---- z-score 参数（最终样本内）----\n"); print(zp, row.names=FALSE)

# 导出三格式
saveRDS(fin, P("clean_analytic_dataset.rds"))
save_csv(fin, P("clean_analytic_dataset.csv"))
w <- as.data.frame(lapply(fin, function(x) if (is.factor(x)) as.character(x) else x))
for (v in names(w)) if (is.character(w[[v]])) w[[v]] <- as.character(w[[v]])
haven::write_dta(w, P("clean_analytic_dataset.dta"), version=15)
log_msg("导出: clean_analytic_dataset.csv (UTF-8) / .rds / .dta  (%d 行 x %d 列)", nrow(fin), ncol(fin))

# 变量字典
dic <- data.frame()
for (v in names(fin)) {
  x <- fin[[v]]; xn <- num(x)
  dic <- rbind(dic, data.frame(
    variable=v, class=paste(class(x),collapse="/"),
    n_nonmissing=sum(!is.na(x)), n_missing=sum(is.na(x)),
    pct_missing=round(100*mean(is.na(x)),2),
    n_unique=length(unique(x[!is.na(x)])),
    min=if(all(is.na(xn))) NA else round(min(xn,na.rm=TRUE),3),
    max=if(all(is.na(xn))) NA else round(max(xn,na.rm=TRUE),3),
    example=paste(head(as.character(x[!is.na(x)]),2),collapse=" | "),
    role=ifelse(grepl("^gold_",v),"gold reference (not for modelling)",
         ifelse(grepl("^z_",v),"standardized core variable",
         ifelse(v %in% c("ID","household_ID"),"key","analytic / audit variable"))),
    stringsAsFactors=FALSE))
}
save_csv(dic, P("05_variable_dictionary.csv"))
log_msg("变量字典: %d 列", nrow(dic))
