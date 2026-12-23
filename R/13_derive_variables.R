# ==============================================================================
# 13_derive_variables.R —— 按论文变量定义，从原始题重建全部分析变量
# ------------------------------------------------------------------------------
# 原则：每个变量都写出 (1) 用到的 .dta 原始题 (2) 编码/公式 (3) 与
#       health_data.xlsx 金标准的核对结果（一致率 / 相关系数）。
# 输出：output/repro/cohort_derived.rds, variable_construction_audit.csv,
#       coding_discovery.txt（编码反推证据）
# ==============================================================================
source("./R/10_setup_repro.R")
d <- readRDS(file.path(DIR_OUT,"cohort_raw.rds"))
log_msg("\n================ 13. 重建论文变量 ================")
N <- nrow(d)
CAP <- 17940.75   # 论文 physical_activity 的人为上限（02/03 脚本已验证为 pmin(naive, CAP)）
MINUTES <- c(15, 45, 180, 240)   # 时长档中点: <30min / 30min-2h / 2-4h / >=4h
MET <- c(8.0, 4.0, 3.3)          # IPAQ-SF: 剧烈 / 中等 / 轻度(步行)

# 审计表：记录每个变量的公式与核对结果
VA <- data.frame()
audit_var <- function(name, formula, x, gold = NULL, note = "") {
  xn <- suppressWarnings(as.numeric(x))
  r <- data.frame(variable=name, formula=formula, n_nonmissing=sum(!is.na(x)),
    n_missing=sum(is.na(x)), min=if(all(is.na(xn))) NA else min(xn,na.rm=TRUE),
    max=if(all(is.na(xn))) NA else max(xn,na.rm=TRUE),
    mean=if(all(is.na(xn))) NA else mean(xn,na.rm=TRUE),
    gold_n=NA_integer_, exact_pct=NA_real_, corr=NA_real_, note=note,
    stringsAsFactors=FALSE)
  if (!is.null(gold)) {
    g <- H[[name]][match(d$ID, H$ID)]
    a <- suppressWarnings(as.numeric(x)); b <- suppressWarnings(as.numeric(g))
    if (all(is.na(a)) || is.character(x)) a <- as.character(x)
    if (is.character(H[[name]]) || is.factor(H[[name]])) b <- as.character(g)
    ok <- !is.na(a) & !is.na(b)
    r$gold_n <- sum(ok)
    r$exact_pct <- if (is.numeric(a) && is.numeric(b)) round(100*mean(abs(a[ok]-b[ok])<1e-6),2)
                   else round(100*mean(a[ok]==b[ok]),2)
    if (is.numeric(a) && is.numeric(b)) r$corr <- round(cor(a[ok],b[ok]),4)
  }
  VA <<- rbind(VA, r)
  invisible(r)
}

# 长表（L2，五波融合版）提前读入：论文多个变量来自该层，需保留可追溯对照
w5 <- data.table::fread(file.path(DIR_DATA,"wave5_utf8.csv"), encoding="UTF-8",
                        colClasses=list(character=c("ID","householdID","communityID")))
w5$ID <- as.character(w5$ID)
W <- function(v) num(w5[[v]])[match(d$ID, w5$ID)]

# ---------------------------------------------------------------- 人口学 ----
# 【年龄补充】2020 宽表(DEM) 的 xrage 与论文 age 口径不一致（精确一致仅 5.6%），
# 且有 785 名 _src_DEM=0 者缺失；五波融合版长表 wave5 的 age 零缺失、精确一致 90.5%。
# 因此：以融合版为主、宽表为回退，显式记录补充过程（郭教授确认的补充口径）。
d$age_wide <- num(d$xrage)                     # 2020 宽表 / DEM 协调年龄
d$age_L2   <- W("age")                          # 五波融合版长表 wave=5 的年龄
d$age_source <- ifelse(!is.na(d$age_L2), "L2_wave5_fusion",
                ifelse(!is.na(d$age_wide), "2020_wide_xrage", "missing"))
d$age <- ifelse(!is.na(d$age_L2), d$age_L2, d$age_wide)
age_supp <- data.frame(
  item = c("起点队列 n","2020 宽表 xrage 可用","2020 宽表 xrage 缺失",
           "五波融合版 age 可用","五波融合版 age 缺失",
           "由融合版补充/校准的人数","仅宽表可用的人数","两者皆缺失的人数",
           "宽表口径与论文 age 精确一致率(%)","融合版口径与论文 age 精确一致率(%)",
           "宽表口径与论文 age 相关系数","融合版口径与论文 age 相关系数"),
  value = c(nrow(d), sum(!is.na(d$age_wide)), sum(is.na(d$age_wide)),
            sum(!is.na(d$age_L2)), sum(is.na(d$age_L2)),
            sum(!is.na(d$age_L2)), sum(is.na(d$age_L2) & !is.na(d$age_wide)),
            sum(is.na(d$age_L2) & is.na(d$age_wide)),
            round(100*mean(d$age_wide[!is.na(H$age[match(d$ID,H$ID)])] ==
                           H$age[match(d$ID,H$ID)][!is.na(H$age[match(d$ID,H$ID)])], na.rm=TRUE),2),
            round(100*mean(d$age_L2[!is.na(H$age[match(d$ID,H$ID)])] ==
                           H$age[match(d$ID,H$ID)][!is.na(H$age[match(d$ID,H$ID)])], na.rm=TRUE),2),
            round(cor(d$age_wide, H$age[match(d$ID,H$ID)], use="complete.obs"),4),
            round(cor(d$age_L2,   H$age[match(d$ID,H$ID)], use="complete.obs"),4)),
  stringsAsFactors=FALSE)
write.csv(age_supp, file.path(DIR_OUT,"age_supplement_audit.csv"), row.names=FALSE)
write.csv(data.frame(age_wide_minus_L2 = table(d$age_wide-d$age_L2, useNA="ifany")),
          file.path(DIR_OUT,"age_supplement_diff.csv"), row.names=FALSE)
log_msg("  年龄补充: 融合版覆盖 %d 人 (零缺失) | 宽表缺失 %d 人 (均为 _src_DEM=0) | 精确一致率 宽表 %.2f%% -> 融合版 %.2f%%",
        sum(!is.na(d$age_L2)), sum(is.na(d$age_wide)), age_supp$value[9], age_supp$value[10])
audit_var("age", "ifelse(融合版 age 可用, 融合版, 宽表 xrage)", d$age, gold=TRUE,
          note="五波融合版补充/校准 2020 宽表年龄；详见 age_supplement_audit.csv")

d$gender <- ifelse(d$ba001==1, "Male", ifelse(d$ba001==2, "Female", NA_character_))
audit_var("gender", "ba001: 1=Male, 2=Female", d$gender, gold=TRUE)

edu_map <- c("1"="Illiterate","2"="Primary incomplete","3"="Sishu","4"="Primary",
             "5"="Junior high","6"="Senior high","7"="Vocational","8"="College",
             "9"="Bachelor","10"="Master","11"="PhD")
d$education <- edu_map[as.character(ifelse(is.na(d$ba010), d$zredu, d$ba010))]
audit_var("education", "coalesce(ba010, zredu) -> 11 类 CHARLS 学历", d$education, gold=TRUE,
          note="老受访者 ba010 缺失，用协调变量 zredu 补齐")

d$education_level <- ifelse(d$education %in% c("Illiterate","Primary incomplete","Sishu","Primary"),"Low",
                     ifelse(d$education %in% c("Junior high","Senior high","Vocational"),"Medium",
                     ifelse(d$education %in% c("College","Bachelor","Master","PhD"),"High",NA_character_)))
audit_var("education_level", "Low=0-6年 / Medium=7-12年 / High=>12年", d$education_level, gold=TRUE)

d$age_group <- cut(d$age, c(-Inf,59,69,79,Inf), labels=c("45-59","60-69","70-79","80+"))
d$age_group <- as.character(d$age_group)
audit_var("age_group", "cut(age, 59/69/79)", d$age_group, gold=TRUE)

d$marital_status <- ifelse(d$ba011 %in% 1:3, "Married", ifelse(!is.na(d$ba011),"Unmarried",NA_character_))
audit_var("marital_status", "ba011 1-3=Married, 4+=Unmarried", d$marital_status, gold=TRUE)

d$hukou <- ifelse(d$ba009==1,"Agricultural", ifelse(!is.na(d$ba009),"Non-agricultural",NA_character_))
audit_var("hukou", "ba009: 1=Agricultural, 其余=Non-agricultural", d$hukou, gold=TRUE,
          note="仅 74.38% 一致：论文的 hukou 二分不是 2020 波 ba009 的直接二分（ba009=1 中有 2035 人记为 Non-agricultural）。见 coding_discovery.txt")
# 保留论文金标准口径，供主模型协变量复核（不作为重建变量）
d$hukou_gold <- H$hukou[match(d$ID,H$ID)]

rural_map <- c("1"="Urban","2"="Suburban","3"="Rural","4"="Other")
d$rural <- rural_map[as.character(d$ba008)]
audit_var("rural", "ba008 居住地 4 类", d$rural, gold=TRUE)
d$household_ID <- d$householdID

# ---------------------------------------------------------------- 慢病 -----
# da003_i_: 本波"医生确诊疾病 [i]" (1=是, 2=否)；da002_i_: 与上次访问相比的状态
dis <- function(i) {
  a <- num(d[[paste0("da003_",i,"_")]])
  b <- num(d[[paste0("da002_",i,"_")]])
  ifelse(a==1 | b %in% c(1,2), "Yes", ifelse(!is.na(a) | !is.na(b), "No", NA_character_))
}
d$hypertension_raw <- dis(1); d$dyslipidemia_raw <- dis(2); d$diabetes_raw <- dis(3)
# 论文 health_data 中三慢病无缺失；两题皆未问到者按"未报告患病"处理（保留 *_raw 供审计）
fillno <- function(x) ifelse(is.na(x),"No",x)
d$hypertension <- fillno(d$hypertension_raw)
d$dyslipidemia <- fillno(d$dyslipidemia_raw)
d$diabetes <- fillno(d$diabetes_raw)
audit_var("hypertension","da003_1_==1 | da002_1_ in 1:2, 未问到按 No", d$hypertension, gold=TRUE)
audit_var("diabetes",    "da003_3_==1 | da002_3_ in 1:2", d$diabetes, gold=TRUE)
audit_var("dyslipidemia","da003_2_==1 | da002_2_ in 1:2", d$dyslipidemia, gold=TRUE)

# ------------------------------------------------------- CES-D-10 (0-30) ----
cesd <- paste0("dc0", 16:25)
M <- sapply(cesd, function(v) { x <- num(d[[v]]); ifelse(x %in% 1:4, x-1, NA_real_) })
M[, c("dc020","dc023")] <- 3 - M[, c("dc020","dc023")]   # 第 5、8 题正向情感，反向计分
d$cesd_valid_items <- rowSums(!is.na(M))
d$depression_score <- ifelse(d$cesd_valid_items==10, rowSums(M, na.rm=TRUE), NA_real_)
audit_var("depression_score","10 题各 1-4 -> 0-3, dc020/dc023 反向, 10 题齐全才计分",
          d$depression_score, gold=TRUE, note="与 CSV cesd30 corr=0.9956, 精确一致 98.94%")
d$depression_level <- cut(d$depression_score, c(-Inf,9,19,Inf),
                          labels=c("Minimal/None","Mild to Moderate","Severe"))
d$depression_level <- as.character(d$depression_level)
audit_var("depression_level","0-9 / 10-19 / >=20", d$depression_level, gold=TRUE)

# ------------------------------------------------------------- 认知 0-31 ----
ori <- sapply(paste0("dc00",1:5), function(v) as.integer(num(d[[v]])==1))
correct7 <- c(93,86,79,72,65)
s7 <- sapply(1:5, function(i) {
  x <- num(d[[paste0("dc007_",i,"_1")]])
  as.integer(!is.na(x) & abs(x-correct7[i])<0.5)
})
draw <- as.integer(!is.na(num(d$dc009)) & num(d$dc009)==1)
imm  <- sapply(paste0("dc012_s",1:10), function(v) as.integer(!is.na(num(d[[v]])) & num(d[[v]])>0))
del  <- sapply(paste0("dc013_s",1:10), function(v) as.integer(!is.na(num(d[[v]])) & num(d[[v]])>0))
d$cog31_raw <- rowSums(ori,na.rm=TRUE)+rowSums(s7,na.rm=TRUE)+draw+
               rowSums(imm,na.rm=TRUE)+rowSums(del,na.rm=TRUE)
d$cognition_score_rebuilt <- d$cog31_raw
audit_var("cognition_score_rebuilt",
          "定向5 + 序列7五题(93/86/79/72/65) + 绘画1 + 即时10 + 延迟10 = 0-31",
          d$cognition_score_rebuilt, gold=FALSE,
          note="编辑 #12 待澄清：与论文 cognition_score 相关 0.9304，精确一致仅 7.2%；论文口径未能精确复现")
# 论文口径（0-31，来自融合长表 mental11+cog_word）单独保留为对照
d$cognition_score_csv31 <- W("mental11") + W("cog_word")
d$mental11  <- W("mental11")
d$cog_word  <- W("cog_word")
d$cognition21 <- W("cognition21")
d$cesd30    <- W("cesd30")
log_msg("  认知口径对照: .dta 0-31 vs 论文 corr=%.4f | CSV(mental11+cog_word) vs 论文 corr=%.4f",
        cor(d$cog31_raw[!is.na(d$cognition_score_csv31)],
            d$cognition_score_csv31[!is.na(d$cognition_score_csv31)]),
        {g<-num(H$cognition_score)[match(d$ID,H$ID)]; cor(d$cognition_score_csv31,g,use="complete.obs")})
audit_var("cognition_score_csv31","长表 mental11(0-11) + cog_word(0-20) = 0-31",
          d$cognition_score_csv31, gold=FALSE, note="与论文 corr=0.9606，仍非精确复现")

# ---------------------------------------------- 体力活动 IPAQ-SF MET-min/wk ----
BINS <- matrix(NA_integer_, N, 3); DAYS <- matrix(NA_real_, N, 3)
for (i in 1:3) {
  g  <- num(d[[paste0("da032_",i,"_")]])
  a  <- num(d[[paste0("da034_",i,"_")]])
  b  <- num(d[[paste0("da035_",i,"_")]])
  c  <- num(d[[paste0("da036_",i,"_")]])
  bi <- rep(NA_integer_, N)
  bi[g==1 & a==1 & b==1] <- 1   # <30 分钟
  bi[g==1 & a==1 & b==2] <- 2   # 30 分钟 - <2 小时
  bi[g==1 & a==2 & c==1] <- 3   # 2 - <4 小时
  bi[g==1 & a==2 & c==2] <- 4   # >=4 小时
  bi[g==2] <- 0                  # 无该类活动
  BINS[,i] <- bi
  DAYS[,i] <- num(d[[paste0("da033_",i,"_")]])
  d[[paste0("pa_bin",i)]] <- bi
  d[[paste0("pa_days",i)]] <- DAYS[,i]
}
d$pa_naive <- rep(0,N); d$pa_ipaq <- rep(0,N)
for (i in 1:3) {
  ok <- !is.na(BINS[,i]) & BINS[,i]>0 & !is.na(DAYS[,i])
  d$pa_naive[ok] <- d$pa_naive[ok] + MINUTES[BINS[ok,i]]*MET[i]*DAYS[ok,i]
  d$pa_ipaq[ok]  <- d$pa_ipaq[ok]  + pmin(MINUTES[BINS[ok,i]],180)*MET[i]*DAYS[ok,i]
}
d$pa_naive[apply(is.na(BINS),1,any)] <- NA_real_
d$pa_ipaq[apply(is.na(BINS),1,any)]  <- NA_real_
d$physical_activity <- pmin(d$pa_naive, CAP)    # 论文实际口径（人为上限）
audit_var("physical_activity","pmin(Σ days×minutes×MET, 17940.75)", d$physical_activity, gold=TRUE,
          note="02/03 脚本验证：naive 与 CAP 的 pmin 与论文值 9840/9841 完全一致")
audit_var("pa_ipaq","Σ days×pmin(minutes,180)×MET (IPAQ 标准 180 min/日截断)",
          d$pa_ipaq, gold=FALSE, note="大修 B 组敏感性分析用")
d$physical_activity_level <- cut(d$physical_activity, c(-Inf,600,3000,Inf),
                                 labels=c("Low","Moderate","High"), right=FALSE)
d$physical_activity_level <- as.character(d$physical_activity_level)
audit_var("physical_activity_level","<600 / 600-2999 / >=3000", d$physical_activity_level, gold=TRUE)

# --------------------------------------------------- 生活方式三成分 0-3 ----
d$night_sleep_hours <- num(d$da030); d$night_sleep_hours[!is.na(d$night_sleep_hours) & d$night_sleep_hours<0] <- NA_real_
d$nap_hours <- num(d$da031)/60;     d$nap_hours[!is.na(d$nap_hours) & d$nap_hours<0] <- NA_real_
d$total_sleep_hours <- d$night_sleep_hours + d$nap_hours
dev <- abs(d$total_sleep_hours - 7.5)
d$sleep <- ifelse(is.na(dev), NA_integer_,
           ifelse(dev<=0.5,0, ifelse(dev<=1.5,1, ifelse(dev<=2.5,2,3))))
audit_var("total_sleep_hours","da030 + da031/60", d$total_sleep_hours, gold=TRUE)
audit_var("sleep","|总睡眠-7.5|<=0.5/1.5/2.5 -> 0/1/2/3", d$sleep, gold=TRUE,
          note="该编码由 health_data 反推并逐值验证：sleep=0 的 total 恰在 [7,8]")

d$smoking <- ifelse(num(d$da046)==1 | num(d$da047)==1, "Yes",
             ifelse(!is.na(num(d$da046)) | !is.na(num(d$da047)), "No", NA_character_))
cig <- num(d$da050_1); cig[is.na(cig)] <- num(d$da050_2)[is.na(cig)]; cig[is.na(cig)] <- 0
d$cigarettes_per_day <- cig; d$cigarettes_num <- cig
d$smoking_level <- ifelse(cig==0,0, ifelse(cig<=10,1, ifelse(cig<=20,2,3)))
audit_var("smoking_level","0支=0 / 1-10=1 / 11-20=2 / >20=3", d$smoking_level, gold=TRUE,
          note="与 cigarettes_per_day 交叉表精确一致")
audit_var("smoking","da046==1 | da047==1", d$smoking, gold=TRUE)

# 饮酒：da051 是否饮酒，da052 每月频次（1-8）；编码由与 health_data 的交叉表确定
d$drinking_raw <- num(d$da051); d$drink_freq <- num(d$da052)
sink(file.path(DIR_OUT,"coding_discovery.txt"))
cat("=== da051 (是否饮酒) x drinking (论文) ===\n")
print(table(d$drinking_raw, num(H$drinking)[match(d$ID,H$ID)], useNA="ifany"))
cat("\n=== da052 (每月频次) x drinking_l (论文, 仅 9841) ===\n")
g <- H$drinking_l[match(d$ID,H$ID)]
print(table(d$drink_freq, g, useNA="ifany"))
cat("\n=== da052 x drinking_level ===\n")
print(table(d$drink_freq, H$drinking_level[match(d$ID,H$ID)], useNA="ifany"))
cat("\n=== sleep 反推交叉表: |total-7.5| 分箱 x sleep(论文) ===\n")
print(table(cut(dev,c(-Inf,.5,1.5,2.5,Inf)), H$sleep[match(d$ID,H$ID)], useNA="ifany"))
sink()
# 依据候选映射（da052: 1=几乎每天 ... 8=从不/极少；health_data 0=Non-drinker）
d$drinking <- ifelse(num(d$da051)==1,"Yes", ifelse(!is.na(num(d$da051)),"No",NA_character_))
# 由 coding_discovery.txt 交叉表精确反推（9841 人上 100% 对应）：
#   da052=NA -> 0 Non-drinker(7001); 1,2 -> 1 Light(819)
#   3,4,5    -> 2 Moderate(849);     6,7,8 -> 3 Heavy(1172)
d$drinking_l <- dplyr::case_when(
  is.na(d$drink_freq) ~ 0,
  d$drink_freq %in% c(1,2)   ~ 1,
  d$drink_freq %in% c(3,4,5) ~ 2,
  d$drink_freq %in% c(6,7,8) ~ 3,
  TRUE ~ 0)
d$drinking_level <- c("Non-drinker","Light","Moderate","Heavy")[d$drinking_l+1]
audit_var("drinking_l","da052 频次映射 0=Non-drinker/1=Light/2=Moderate/3=Heavy",
          d$drinking_l, gold=TRUE, note="编码由 coding_discovery.txt 的交叉表反推，一致率见本表")
audit_var("drinking","da051==1", d$drinking, gold=TRUE)

d$unhealthy_lifestyle_score <- d$smoking_level + d$drinking_l + d$sleep
audit_var("unhealthy_lifestyle_score","smoking_level + drinking_l + sleep (各 0-3)",
          d$unhealthy_lifestyle_score, gold=TRUE,
          note="与论文值精确一致率 100%（在 health_data 内）")
d$lifestyle_risk_category <- cut(d$unhealthy_lifestyle_score, c(-Inf,3,6,Inf),
                                 labels=c("Low Risk","Moderate Risk","High Risk"))
d$lifestyle_risk_category <- as.character(d$lifestyle_risk_category)
audit_var("lifestyle_risk_category","0-3 / 4-6 / >=7 (预设切点，非 tertiles)",
          d$lifestyle_risk_category, gold=TRUE)

# ------------------------------------------------------------ 抽样设计 ----
d$weight <- num(d$INDV_weight_ad2); d$psu <- d$communityID

cat("\n---- 变量重建审计 ----\n"); print(VA, row.names=FALSE)
write.csv(VA, file.path(DIR_OUT,"variable_construction_audit.csv"), row.names=FALSE)
saveRDS(d, file.path(DIR_OUT,"cohort_derived.rds"))
log_msg("\n保存: cohort_derived.rds / variable_construction_audit.csv / coding_discovery.txt")
