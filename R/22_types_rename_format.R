# ==============================================================================
# 22_types_rename_format.R —— 变量派生 + S5 类型转换 + S6 格式标准化 + S7 重命名
# 与 13 脚本同口径，但修正"延迟回忆"为 DC028（13 脚本误用 dc013）
# ==============================================================================
source("./R/20_init_contract.R")
log_msg("\n================ S5/S6/S7 变量派生、类型、格式与命名 ================")
d <- readRDS(P("cohort_wide_raw.rds"))
N <- nrow(d)
# haven_labelled -> 底层数值（保留原始数值而非标签文本）
d <- as.data.frame(lapply(d, function(x) if (inherits(x, "haven_labelled")) as.numeric(x) else x),
                   stringsAsFactors = FALSE)
type_before <- data.frame(column = names(d),
  class_before = vapply(d, function(x) paste(class(x), collapse="/"), character(1)),
  na_before = vapply(d, function(x) sum(is.na(x)), integer(1)),
  stringsAsFactors = FALSE)

# ---- 外部来源：五波融合版长表 (L2_) 与论文金标准 ----
w5 <- fread(P_L2, encoding = "UTF-8", colClasses = list(character = c("ID","householdID","communityID")))
w5$ID <- as.character(w5$ID)
names(w5)[-1] <- paste0("L2_", names(w5)[-1])
i5 <- match(d$ID, w5$ID)
for (v in setdiff(names(w5), "ID")) d[[v]] <- w5[[v]][i5]
log_msg("五波融合版长表匹配: %d / %d (L2_ 前缀)", sum(!is.na(i5)), N)
H <- read.xlsx(P_GOLD); H$ID <- as.character(H$ID)
d$in_gold <- as.integer(d$ID %in% H$ID)
G <- d$in_gold == 1
log_msg("论文金标准 9,841 人标记: %d", sum(G))

CAP <- 17940.75; MINUTES <- c(15,45,180,240); MET <- c(8.0,4.0,3.3)
W <- function(v) num(d[[paste0("L2_", v)]])

# ---------------------------------------------------------------- 变量构建审计 ----
VA <- data.frame()
audit_var <- function(name, formula, unit_range, x, gold = FALSE, note = "") {
  xn <- num(x)
  r <- data.frame(variable=name, formula=formula, unit_or_range=unit_range,
    n_nonmissing=sum(!is.na(x)), n_missing=sum(is.na(x)),
    min=if(all(is.na(xn))) NA else round(min(xn,na.rm=TRUE),3),
    max=if(all(is.na(xn))) NA else round(max(xn,na.rm=TRUE),3),
    mean=if(all(is.na(xn))) NA else round(mean(xn,na.rm=TRUE),3),
    gold_exact_pct=NA_real_, gold_corr=NA_real_, note=note, stringsAsFactors=FALSE)
  if (gold && name %in% names(H)) {
    g <- H[[name]][match(d$ID, H$ID)]
    if (is.numeric(x) || is.integer(x)) { a <- xn; b <- num(g) }
    else { a <- as.character(x); b <- as.character(g) }
    ok <- !is.na(a) & !is.na(b)
    if (is.numeric(a) && is.numeric(b)) {
      r$gold_exact_pct <- round(100*mean(abs(a[ok]-b[ok])<1e-6),2)
      r$gold_corr <- round(cor(a[ok],b[ok]),4)
    } else r$gold_exact_pct <- round(100*mean(a[ok]==b[ok]),2)
  }
  VA <<- rbind(VA, r); invisible(r)
}

# ------------------------------------------------------------------ 人口学 ----
d$age_wide <- num(d$xrage)
d$age_L2   <- W("age")
d$age_source <- ifelse(!is.na(d$age_L2), "L2_wave5_fusion",
                ifelse(!is.na(d$age_wide), "2020_wide_xrage", "missing"))
d$age <- ifelse(!is.na(d$age_L2), d$age_L2, d$age_wide)
audit_var("age","L2 age 优先, xrage 兜底 (B6)","years", d$age, gold=TRUE,
          note="宽表 xrage 与论文 age 精确一致 5.63%，融合版 90.54%")

d$gender <- ifelse(d$ba001==1,"Male", ifelse(d$ba001==2,"Female",NA_character_))
edu_map <- c("1"="Illiterate","2"="Primary incomplete","3"="Sishu","4"="Primary",
             "5"="Junior high","6"="Senior high","7"="Vocational","8"="College",
             "9"="Bachelor","10"="Master","11"="PhD")
d$education <- edu_map[as.character(ifelse(is.na(d$ba010), d$zredu, d$ba010))]
d$education_level <- ifelse(d$education %in% c("Illiterate","Primary incomplete","Sishu","Primary"),"Low",
                     ifelse(d$education %in% c("Junior high","Senior high","Vocational"),"Medium",
                     ifelse(d$education %in% c("College","Bachelor","Master","PhD"),"High",NA_character_)))
d$age_group <- as.character(cut(d$age, c(-Inf,59,69,79,Inf), labels=c("45-59","60-69","70-79","80+")))
d$marital_status <- ifelse(d$ba011 %in% 1:3,"Married", ifelse(!is.na(d$ba011),"Unmarried",NA_character_))
d$hukou <- ifelse(d$ba009==1,"Agricultural", ifelse(!is.na(d$ba009),"Non-agricultural",NA_character_))
d$rural <- c("1"="Urban","2"="Suburban","3"="Rural","4"="Other")[as.character(d$ba008)]
d$household_ID <- d$householdID
for (v in c("gender","education_level","age_group","marital_status","hukou","rural"))
  audit_var(v, "见 02_rename_map.csv", "categorical", d[[v]], gold = v %in% names(H),
            note = if (v=="hukou") "2020 波 ba009 仅 74.38% 可复现论文二分" else "")

# -------------------------------------------------------------------- 慢病 ----
dis <- function(i) {
  a <- num(d[[paste0("da003_",i,"_")]]); b <- num(d[[paste0("da002_",i,"_")]])
  ifelse(a==1 | b %in% c(1,2), "Yes", ifelse(!is.na(a) | !is.na(b),"No",NA_character_))
}
d$hypertension_raw <- dis(1); d$dyslipidemia_raw <- dis(2); d$diabetes_raw <- dis(3)
# 论文口径已核实：三慢病 100% 来自五波融合版长表 L2_<condition>==1
# (da003/da002 口径在 9841 内漏掉 1583/429/938 人，仅保留为 *_raw 对照)
for (v in c("hypertension","dyslipidemia","diabetes")) {
  l2 <- num(d[[paste0("L2_",v)]])
  d[[v]] <- ifelse(l2==1,"Yes", ifelse(!is.na(l2),"No",NA_character_))
}
for (v in c("hypertension","dyslipidemia","diabetes"))
  audit_var(v, "L2_<condition>==1 -> Yes (五波融合版, 论文口径); 2020 波 da003/da002 保留为 *_raw",
            "Yes/No", d[[v]], gold=TRUE, note="与论文 health_data.xlsx 精确一致 100%")

# ------------------------------------------------------------- CES-D-10 ----
cesd <- paste0("dc0", 16:25)
M <- sapply(cesd, function(v) { x <- num(d[[v]]); ifelse(x %in% 1:4, x-1, NA_real_) })
M[, c("dc020","dc023")] <- 3 - M[, c("dc020","dc023")]
d$cesd_valid_items <- rowSums(!is.na(M))
d$depression_score <- ifelse(d$cesd_valid_items==10, rowSums(M), NA_real_)
d$cesd_score_prorated <- ifelse(d$cesd_valid_items>=8, rowMeans(M,na.rm=TRUE)*10, NA_real_)
d$cesd_score_strict <- d$depression_score
d$depression_level <- as.character(cut(d$depression_score, c(-Inf,9,19,Inf),
                        labels=c("Minimal/None","Mild to Moderate","Severe")))
audit_var("depression_score","10 题 1-4 -> 0-3, dc020/dc023 反向, 10 题齐全","0-30", d$depression_score, gold=TRUE)
audit_var("cesd_score_prorated",">=8 有效题 rowMeans*10 (B1 主口径)","0-30", d$cesd_score_prorated)
audit_var("cesd_score_strict","10 题齐全 (B1 并列口径)","0-30", d$cesd_score_strict)
audit_var("depression_level","0-9 / 10-19 / >=20","categorical", d$depression_level, gold=TRUE)

# ------------------------------------------------------- 认知 0-31 (修正) ----
cog_items <- c(paste0("dc00",1:5), paste0("dc007_",1:5,"_1"), "dc009",
               paste0("dc012_s",1:10), paste0("dc028_s",1:10))
Mvalid <- sapply(cog_items, function(v) !is.na(num(d[[v]])))
d$cog_valid_items <- rowSums(Mvalid)
ori <- sapply(paste0("dc00",1:5), function(v) as.integer(num(d[[v]])==1))
s7 <- sapply(1:5, function(i) { x <- num(d[[paste0("dc007_",i,"_1")]])
  as.integer(!is.na(x) & abs(x-c(93,86,79,72,65)[i])<0.5) })
draw <- as.integer(!is.na(num(d$dc009)) & num(d$dc009)==1)
imm <- sapply(paste0("dc012_s",1:10), function(v) as.integer(!is.na(num(d[[v]])) & num(d[[v]])>0))
del <- sapply(paste0("dc028_s",1:10), function(v) as.integer(!is.na(num(d[[v]])) & num(d[[v]])>0))
d$cognition_score_rebuilt <- rowSums(ori,na.rm=TRUE)+rowSums(s7,na.rm=TRUE)+draw+
                             rowSums(imm,na.rm=TRUE)+rowSums(del,na.rm=TRUE)
d$cognition_score <- ifelse(d$cog_valid_items>=26, d$cognition_score_rebuilt, NA_real_)
d$cognition_score_csv31 <- W("mental11") + W("cog_word")
d$cognition21 <- W("cognition21"); d$mental11 <- W("mental11"); d$cog_word <- W("cog_word")
audit_var("cognition_score","定向5+序列7(5)+绘画1+即时(DC012)10+延迟(DC028)10, 有效题>=26 掩码 (B1)",
          "0-31", d$cognition_score, gold=TRUE,
          note="延迟题已由 dc013 修正为 dc028；论文 cognition_score 为 0.5 步长自定义口径，仅作金标准对照")
audit_var("cognition_score_rebuilt","同上，未加有效性掩码","0-31", d$cognition_score_rebuilt)
audit_var("cognition_score_csv31","L2 mental11(0-11) + cog_word(0-20)","0-31", d$cognition_score_csv31)
audit_var("cognition21","五波融合版认知能力(0~21分)","0-21", d$cognition21)

# ------------------------------------------------- 体力活动 IPAQ-SF ----
BINS <- matrix(NA_integer_, N, 3); DAYS <- matrix(NA_real_, N, 3)
for (i in 1:3) {
  g <- num(d[[paste0("da032_",i,"_")]]); a <- num(d[[paste0("da034_",i,"_")]])
  b <- num(d[[paste0("da035_",i,"_")]]); c <- num(d[[paste0("da036_",i,"_")]])
  bi <- rep(NA_integer_, N)
  bi[g==1 & a==1 & b==1] <- 1; bi[g==1 & a==1 & b==2] <- 2
  bi[g==1 & a==2 & c==1] <- 3; bi[g==1 & a==2 & c==2] <- 4
  bi[g==2] <- 0
  BINS[,i] <- bi; DAYS[,i] <- num(d[[paste0("da033_",i,"_")]])
  d[[paste0("pa_bin",i)]] <- bi; d[[paste0("pa_days",i)]] <- DAYS[,i]
}
d$pa_naive <- rep(0,N); d$pa_ipaq <- rep(0,N)
for (i in 1:3) {
  ok <- !is.na(BINS[,i]) & BINS[,i]>0 & !is.na(DAYS[,i])
  d$pa_naive[ok] <- d$pa_naive[ok] + MINUTES[BINS[ok,i]]*MET[i]*DAYS[ok,i]
  d$pa_ipaq[ok]  <- d$pa_ipaq[ok]  + pmin(MINUTES[BINS[ok,i]],180)*MET[i]*DAYS[ok,i]
}
d$pa_naive[apply(is.na(BINS),1,any)] <- NA_real_
d$pa_ipaq[apply(is.na(BINS),1,any)]  <- NA_real_
d$physical_activity <- pmin(d$pa_naive, CAP)
d$ceiling_flag <- as.integer(!is.na(d$physical_activity) & abs(d$physical_activity - CAP) < 1e-6)
d$physical_activity_level <- as.character(cut(d$physical_activity, c(-Inf,600,3000,Inf),
                                labels=c("Low","Moderate","High"), right=FALSE))
audit_var("physical_activity","pmin(Σ days×minutes×MET, 17940.75) (B3 主口径)",
          "MET-min/week", d$physical_activity, gold=TRUE)
audit_var("pa_ipaq","Σ days×pmin(minutes,180)×MET (B3 敏感性口径)","MET-min/week", d$pa_ipaq)
audit_var("pa_naive","未截断的 Σ days×minutes×MET","MET-min/week", d$pa_naive)
audit_var("physical_activity_level","<600 / 600-2999 / >=3000","categorical", d$physical_activity_level, gold=TRUE)
log_msg("  ceiling_flag (physical_activity==17940.75): 全队列 %d 人 | 论文 9841 内 %d 人",
          sum(d$ceiling_flag==1), sum(d$ceiling_flag==1 & G))

# ------------------------------------------------------- 生活方式 0-9 ----
d$night_sleep_hours <- num(d$da030); d$night_sleep_hours[!is.na(d$night_sleep_hours) & d$night_sleep_hours<0] <- NA_real_
d$nap_hours <- num(d$da031)/60; d$nap_hours[!is.na(d$nap_hours) & d$nap_hours<0] <- NA_real_
d$total_sleep_hours <- d$night_sleep_hours + d$nap_hours
dev <- abs(d$total_sleep_hours - 7.5)
d$sleep <- ifelse(is.na(dev), NA_integer_,
           ifelse(dev<=0.5,0, ifelse(dev<=1.5,1, ifelse(dev<=2.5,2,3))))
d$smoking <- ifelse(num(d$da046)==1 | num(d$da047)==1,"Yes",
             ifelse(!is.na(num(d$da046)) | !is.na(num(d$da047)),"No",NA_character_))
cig <- num(d$da050_1); cig[is.na(cig)] <- num(d$da050_2)[is.na(cig)]; cig[is.na(cig)] <- 0
d$cigarettes_per_day <- cig
d$smoking_level <- ifelse(cig==0,0, ifelse(cig<=10,1, ifelse(cig<=20,2,3)))
d$drinking <- ifelse(num(d$da051)==1,"Yes", ifelse(!is.na(num(d$da051)),"No",NA_character_))
d$drink_freq <- num(d$da052)
d$drinking_l <- dplyr::case_when(is.na(d$drink_freq) ~ 0,
  d$drink_freq %in% c(1,2) ~ 1, d$drink_freq %in% c(3,4,5) ~ 2,
  d$drink_freq %in% c(6,7,8) ~ 3, TRUE ~ 0)
d$drinking_level <- c("Non-drinker","Light","Moderate","Heavy")[d$drinking_l+1]
d$unhealthy_lifestyle_score <- d$smoking_level + d$drinking_l + d$sleep
d$lifestyle_risk_category <- as.character(cut(d$unhealthy_lifestyle_score, c(-Inf,3,6,Inf),
                                labels=c("Low Risk","Moderate Risk","High Risk")))
for (v in c("sleep","smoking_level","drinking_l","unhealthy_lifestyle_score","total_sleep_hours"))
  audit_var(v, "见 02_rename_map.csv", "0-3 / 0-9 / hours", d[[v]], gold = v %in% names(H))
audit_var("lifestyle_risk_category","0-3 / 4-6 / >=7 (预设切点)","categorical", d$lifestyle_risk_category, gold=TRUE)

d$weight <- num(d$INDV_weight_ad2); d$psu <- d$communityID
save_csv(VA, P("02_variable_audit.csv"))
cat("\n---- 变量构建审计 ----\n"); print(VA[,c("variable","n_nonmissing","min","max","mean","gold_exact_pct","gold_corr")], row.names=FALSE)

# ------------------------------------------------------------- S5 类型转换 ----
KEY <- c("ID","householdID","household_ID","communityID","psu")
for (v in intersect(KEY, names(d))) d[[v]] <- as.character(d[[v]])
FAC <- list(education_level=c("Low","Medium","High"),
            physical_activity_level=c("Low","Moderate","High"),
            depression_level=c("Minimal/None","Mild to Moderate","Severe"),
            lifestyle_risk_category=c("Low Risk","Moderate Risk","High Risk"),
            age_group=c("45-59","60-69","70-79","80+"),
            gender=c("Male","Female"), marital_status=c("Married","Unmarried"),
            hukou=c("Agricultural","Non-agricultural"),
            hypertension=c("No","Yes"), diabetes=c("No","Yes"), dyslipidemia=c("No","Yes"),
            drinking_level=c("Non-drinker","Light","Moderate","Heavy"),
            age_source=c("L2_wave5_fusion","2020_wide_xrage","missing"))
for (v in names(FAC)) if (v %in% names(d)) d[[v]] <- factor(as.character(d[[v]]), levels=FAC[[v]])
ld <- data.frame(variable=names(FAC), levels=paste(sapply(FAC,paste,collapse=" / "),""), stringsAsFactors=FALSE)
save_csv(ld, P("02_label_dictionary.csv"))

type_after <- data.frame(column = names(d),
  class_after = vapply(d, function(x) paste(class(x), collapse="/"), character(1)),
  na_after = vapply(d, function(x) sum(is.na(x)), integer(1)), stringsAsFactors=FALSE)
tt <- merge(type_before, type_after, by="column", all.x=TRUE)
tt$na_delta <- tt$na_after - tt$na_before
save_csv(tt, P("02_type_conversion.csv"))
log_msg("类型转换: %d 列; NA 增量非 0 的列 %d (应仅来自派生)", nrow(tt), sum(tt$na_delta!=0 & !is.na(tt$na_delta)))

# ------------------------------------------------- S6/S7 命名规范与重命名映射 ----
ANA <- c("ID","household_ID","age","age_source","age_group","gender","education","education_level",
 "marital_status","hukou","rural","hypertension","diabetes","dyslipidemia",
 "cognition_score","cognition_score_rebuilt","cognition_score_csv31","cognition21","cog_valid_items",
 "physical_activity","pa_naive","pa_ipaq","physical_activity_level","ceiling_flag",
 "depression_score","cesd_score_prorated","cesd_score_strict","cesd_valid_items","depression_level",
 "smoking_level","drinking_l","sleep","night_sleep_hours","nap_hours","total_sleep_hours",
 "unhealthy_lifestyle_score","lifestyle_risk_category","weight","psu","in_gold")
snake <- function(x) grepl("^[a-z][a-z0-9_]*$", x)
nc <- data.frame(variable=ANA, is_snake_case=as.integer(snake(ANA)),
  duplicate=as.integer(duplicated(ANA)), exists=as.integer(ANA %in% names(d)), stringsAsFactors=FALSE)
save_csv(nc, P("02_naming_check.csv"))
log_msg("命名规范: %d/%d 符合 snake_case, 重复 %d, 未生成 %d",
        sum(nc$is_snake_case), nrow(nc), sum(nc$duplicate), sum(!nc$exists))

RN <- data.frame(
  analytic_variable = ANA,
  source_items_or_formula = c(
    "ID (12-digit character)","householdID","L2_age / xrage","B6 fallback rule","cut(age,59/69/79)",
    "ba001","coalesce(ba010,zredu)","0-6/7-12/>12 years","ba011 1-3 vs 4+","ba009","ba008",
    "L2_hypertension==1","L2_diabetes==1","L2_dyslipidemia==1",
    "31-item battery, >=26 valid (B1)","same, unmasked","L2_mental11+L2_cog_word","wave5 cognition21",
    "count of 31 non-NA cognition items","pmin(pa_naive,17940.75) (B3)","raw IPAQ sum",
    "180 min/day truncated IPAQ","cut(<600/600-2999/>=3000)","pa_naive>=17940.75 (B2)",
    "dc016-025, 10 items","dc016-025, >=8 prorated (B1)","dc016-025, 10 items strict",
    "count of non-NA CES-D items","cut(0-9/10-19/>=20)","da050_1/da050_2","da052",
    "|total_sleep-7.5| bins","da030","da031/60","night+nap","smoking_level+drinking_l+sleep",
    "cut(0-3/4-6/>=7)","INDV_weight_ad2 (B4)","communityID (B4)","health_data.xlsx ID"),
  section = c(rep("§2.2 人口学/协变量",14), rep("§2.2.1 认知",5), rep("§2.2.2 体力活动",5),
              rep("§2.2.3 抑郁",5), rep("§2.2.4 生活方式",8), rep("§2.3 抽样设计",3)),
  stringsAsFactors = FALSE)
save_csv(RN, P("02_rename_map.csv"))

UD <- data.frame(variable=ANA,
  unit=c("id","id","years","source","group","binary","11 categories","Low/Medium/High","binary",
    "binary","4 categories","No/Yes","No/Yes","No/Yes","0-31","0-31","0-31","0-21","0-31",
    "MET-min/week","MET-min/week","MET-min/week","Low/Moderate/High","0/1",
    "0-30","0-30","0-30","0-10","3 levels","0-3","0-3","0-3","hours","hours","hours","0-9",
    "3 levels","weight","PSU","0/1"),
  stringsAsFactors=FALSE)
save_csv(UD, P("02_units_dictionary.csv"))

saveRDS(d, P("cohort_typed.rds"))
log_msg("保存 cohort_typed.rds (%d 行 x %d 列)", nrow(d), ncol(d))
