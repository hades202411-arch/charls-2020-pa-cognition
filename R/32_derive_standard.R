# ==============================================================================
# 32_derive_standard.R —— 按 CHARLS 2020 问卷 / IPAQ-SF / CES-D-10 标准口径派生
# 不引用任何论文口径：无 17940.75 上限、无 0.5 分认知、无 0-3 生活方式评分
# ==============================================================================
source("./R/30_setup_fresh.R")
log_msg("\n================ 32. 标准口径变量派生 ================")
d <- readRDS(P3("cohort_raw.rds")); N <- nrow(d)

DEF <- data.frame()
add_def <- function(variable, definition, source_items, range_or_levels = "", note = "") {
  DEF <<- rbind(DEF, data.frame(variable = variable, definition = definition,
                                source_items = source_items, range_or_levels = range_or_levels,
                                note = note, stringsAsFactors = FALSE))
}

# ---------------------------------------------------------------- 人口学 ----
d$age <- num(d$xrage)
d$age_from_birthyear <- 2020 - num(d$zrbirthyear)
add_def("age", "2020 年访问时年龄", "xrage (DEM)", "years",
        sprintf("与 2020-birthyear 一致率 %.1f%%", 100*mean(abs(d$age - d$age_from_birthyear) < 1.01, na.rm=TRUE)))

d$gender <- factor(ifelse(d$ba001 == 1, "Male", ifelse(d$ba001 == 2, "Female", NA)),
                   levels = c("Male","Female"))
add_def("gender", "性别", "ba001", "Male / Female")

edu11 <- ifelse(is.na(d$ba010), d$zredu, d$ba010)
d$education_11 <- edu11
d$education_level <- factor(
  ifelse(edu11 %in% 1:4, "Primary or below",
  ifelse(edu11 == 5,     "Junior high",
  ifelse(edu11 %in% 6:7, "Senior high/vocational",
  ifelse(edu11 %in% 8:11,"College or above", NA)))),
  levels = c("Primary or below","Junior high","Senior high/vocational","College or above"))
add_def("education_level", "最高学历（11 类归并 4 类）",
        "ba010, 缺失时 zredu",
        "Primary or below(1-4) / Junior high(5) / Senior high or vocational(6-7) / College+(8-11)")

d$marital_status <- factor(ifelse(d$ba011 %in% c(1,2), "Married/partnered",
                           ifelse(d$ba011 %in% 3:6, "Other", NA)),
                           levels = c("Married/partnered","Other"))
add_def("marital_status", "婚姻状况（有配偶 vs 其他）", "ba011 (1,2 有配偶; 3 分居; 4 离异; 5 丧偶; 6 未婚)")

d$hukou <- factor(c("Agricultural","Non-agricultural","Unified","None")[d$ba009],
                  levels = c("Agricultural","Non-agricultural","Unified","None"))
d$hukou_bin <- factor(ifelse(d$ba009 == 1, "Agricultural",
                      ifelse(d$ba009 %in% c(2,3), "Non-agricultural", NA)),
                      levels = c("Agricultural","Non-agricultural"))
add_def("hukou", "户口类型（4 类原编码）", "ba009: 1 农业 2 非农业 3 统一居民户口 4 无户口")
add_def("hukou_bin", "户口二分（农业 vs 非农业含统一）", "ba009")

d$residence_type <- factor(c("City/town centre","Urban-rural combination","Village","Special area")[d$ba008],
                           levels = c("City/town centre","Urban-rural combination","Village","Special area"))
d$rural <- factor(ifelse(d$ba008 == 3, "Rural", ifelse(d$ba008 %in% c(1,2,4), "Urban/other", NA)),
                  levels = c("Urban/other","Rural"))
add_def("rural", "居住地是否农村", "ba008 == 3 (Village)")

# ------------------------------------------------------------ 慢性病自报 ----
dis <- function(i) {
  a <- num(d[[paste0("da003_", i, "_")]]); b <- num(d[[paste0("da002_", i, "_")]])
  ifelse(a == 1 | b %in% c(1,2,3), "Yes", ifelse(a == 2 | b == 99, "No", NA))
}
d$hypertension   <- factor(dis(1), levels = c("No","Yes"))
d$dyslipidemia   <- factor(dis(2), levels = c("No","Yes"))
d$diabetes       <- factor(dis(3), levels = c("No","Yes"))
d$stroke         <- factor(dis(8), levels = c("No","Yes"))
d$psychiatric    <- factor(dis(11), levels = c("No","Yes"))
d$memory_disease <- factor(dis(12), levels = c("No","Yes"))
d$multimorbidity3 <- rowSums(cbind(d$hypertension=="Yes", d$dyslipidemia=="Yes", d$diabetes=="Yes"))
add_def("hypertension/dyslipidemia/diabetes/stroke/psychiatric/memory_disease",
        "医生曾告知患该病 = da003==1 或 上轮已患且本次仍患(da002 1/2/3)；da003==2 或 da002==99 为否",
        "da003_i / da002_i (i=1高血压 2血脂 3糖尿病 8中风 11情感精神 12记忆相关疾病)",
        "No / Yes")
add_def("multimorbidity3", "三种慢病（高血压/血脂/糖尿病）计数", "da003+da002", "0-3")

# ------------------------------------------------------------- 认知 0-31 ----
# 定向 5 题
ORI <- matrix(sapply(paste0("dc00", 1:5), function(v) num(d[[v]])), nrow = N)
d$cog_orientation <- rowSums(ORI == 1, na.rm = TRUE)
# 序列 7（5 题）：官方规则 = 与前一答案相差 7 即算正确；极端值(>200)视为无效
S7 <- matrix(sapply(1:5, function(k) num(d[[paste0("dc007_", k, "_1")]])), nrow = N)
S7[S7 < 0 | S7 > 200] <- NA
s7o <- matrix(0L, N, 5)
s7s <- matrix(0L, N, 5)
s7o[,1] <- as.integer(!is.na(S7[,1]) & S7[,1] == 93)
s7s[,1] <- s7o[,1]
for (k in 2:5) {
  s7o[,k] <- as.integer(!is.na(S7[,k]) & !is.na(S7[,k-1]) & (S7[,k-1] - S7[,k] == 7))
  s7s[,k] <- as.integer(!is.na(S7[,k]) & S7[,k] == c(93,86,79,72,65)[k])
}
d$cog_serial7       <- rowSums(s7o)   # 官方规则（主口径）
d$cog_serial7_strict <- rowSums(s7s)  # 仅严格等于 93/86/79/72/65
# 绘画
d$cog_drawing <- as.integer(!is.na(num(d$dc009)) & num(d$dc009) == 1)
# 即时与延迟回忆（各 10 词）
IMM <- matrix(sapply(paste0("dc012_s", 1:10), function(v) num(d[[v]])), nrow = N)
DEL <- matrix(sapply(paste0("dc028_s", 1:10), function(v) num(d[[v]])), nrow = N)
d$cog_immediate <- rowSums(IMM > 0, na.rm = TRUE)
d$cog_delayed   <- rowSums(DEL > 0, na.rm = TRUE)

core26 <- cbind(ORI, matrix(num(d$dc009), nrow = N), IMM, DEL)
d$cog_core_complete <- as.integer(rowSums(!is.na(core26)) == 26)
d$cog_valid_items <- rowSums(!is.na(core26)) + rowSums(!is.na(S7))

d$cognition_score <- ifelse(d$cog_core_complete == 1,
                            d$cog_orientation + d$cog_serial7 + d$cog_drawing +
                            d$cog_immediate + d$cog_delayed, NA_real_)
d$cognition_score_strict <- ifelse(d$cog_core_complete == 1,
                            d$cog_orientation + d$cog_serial7_strict + d$cog_drawing +
                            d$cog_immediate + d$cog_delayed, NA_real_)
add_def("cognition_score",
        "0-31 分：定向5 + 序列7(0-5, 官方规则, 未作答记0) + 绘画1 + 即时回忆10 + 延迟回忆10；要求 26 个核心题全部施测",
        "dc001-005, dc007_1..5, dc009, dc012_s1..10, dc028_s1..10",
        "0-31", "核心 26 题任一缺失则 NA；序列7 缺失按 0 分（未完成测试）")
add_def("cog_orientation/cog_serial7/cog_drawing/cog_immediate/cog_delayed",
        "认知分量表得分", "同上", "5 / 5 / 1 / 10 / 10")

# ---------------------------------------------------- 体力活动 IPAQ-SF ----
BIN_MIN <- c(15, 45, 180, 240); MET <- c(8.0, 4.0, 3.3)
PA_days <- matrix(NA_real_, N, 3); PA_min <- matrix(NA_real_, N, 3)
PA_met  <- matrix(NA_real_, N, 3); PA_cap <- matrix(0L, N, 3)
for (i in 1:3) {
  g  <- num(d[[paste0("da032_", i, "_")]])
  dd <- num(d[[paste0("da033_", i, "_")]])
  a  <- num(d[[paste0("da034_", i, "_")]])
  b  <- num(d[[paste0("da035_", i, "_")]])
  cc <- num(d[[paste0("da036_", i, "_")]])
  bin <- rep(NA_integer_, N)
  bin[g == 1 & a == 1 & b == 1] <- 1
  bin[g == 1 & a == 1 & b == 2] <- 2
  bin[g == 1 & a == 2 & cc == 1] <- 3
  bin[g == 1 & a == 2 & cc == 2] <- 4
  bin[g == 2] <- 0
  mm <- ifelse(bin > 0, BIN_MIN[pmax(bin,1)], 0)
  ok <- !is.na(bin) & (bin == 0 | !is.na(dd))
  PA_days[,i] <- ifelse(bin == 0, 0, ifelse(ok, dd, NA))
  PA_min[,i]  <- ifelse(bin == 0, 0, ifelse(ok, mm, NA))
  PA_cap[,i]  <- as.integer(bin > 0 & mm > 180)
  PA_met[,i]  <- ifelse(ok, PA_days[,i] * pmin(PA_min[,i], 180) * MET[i], NA)
}
d$pa_days_vigorous <- PA_days[,1]; d$pa_days_moderate <- PA_days[,2]; d$pa_days_walking <- PA_days[,3]
d$pa_min_vigorous  <- PA_min[,1];  d$pa_min_moderate  <- PA_min[,2];  d$pa_min_walking  <- PA_min[,3]
d$pa_met_vigorous <- PA_met[,1]; d$pa_met_moderate <- PA_met[,2]; d$pa_met_walking <- PA_met[,3]
d$pa_valid <- as.integer(rowSums(is.na(PA_met)) == 0)
d$physical_activity <- ifelse(d$pa_valid == 1, rowSums(PA_met), NA_real_)
d$pa_any_truncated <- as.integer(rowSums(PA_cap) > 0)
add_def("physical_activity",
        "IPAQ-SF 总 MET-min/week = Σ(天数 × min(每日分钟,180) × MET)；MET 8/4/3.3；时长档 15/45/180/240 分钟",
        "da032-036 (1 剧烈 2 中等 3 步行)",
        "MET-min/week", "IPAQ 官方按域截断 180 分钟/日；未截断原值见 pa_naive_met")

pa_naive <- PA_days * PA_min * matrix(MET, N, 3, byrow = TRUE)
d$pa_naive_met <- ifelse(d$pa_valid == 1, rowSums(pa_naive), NA_real_)

# IPAQ 三分类（标准算法）
vig_d <- d$pa_days_vigorous; vig_m <- d$pa_min_vigorous
mod_d <- d$pa_days_moderate; mod_m <- d$pa_min_moderate
wlk_d <- d$pa_days_walking;  wlk_m <- d$pa_min_walking
high <- (!is.na(vig_d) & vig_d >= 3 & d$pa_met_vigorous >= 1500) |
        (!is.na(d$physical_activity) & d$physical_activity >= 3000 &
         (rowSums(cbind(vig_d, mod_d, wlk_d), na.rm = TRUE) >= 7))
moderate <- (!is.na(vig_d) & vig_d >= 3 & vig_m >= 45) |
            (!is.na(mod_d) & mod_d >= 5 & mod_m >= 45) |
            (!is.na(wlk_d) & wlk_d >= 5 & wlk_m >= 45) |
            (!is.na(d$physical_activity) & d$physical_activity >= 600 &
             rowSums(cbind(vig_d, mod_d, wlk_d), na.rm = TRUE) >= 5)
d$physical_activity_level <- factor(ifelse(d$pa_valid == 0, NA,
                                    ifelse(high, "High", ifelse(moderate, "Moderate", "Low"))),
                                    levels = c("Low","Moderate","High"))
add_def("physical_activity_level", "IPAQ 标准三分类（High/Moderate/Low）", "同上",
        "Low / Moderate / High", "按 IPAQ 官方算法；分钟用档位中点 15/45/180/240")

# ---------------------------------------------------------- CES-D-10 ----
CD <- matrix(sapply(paste0("dc0", 16:25), function(v) num(d[[v]])), nrow = N)
CD[CD < 1 | CD > 4] <- NA          # 997/999 -> NA
CD <- CD - 1
CD[, c(5, 8)] <- 3 - CD[, c(5, 8)]  # 第5题(dc020)、第8题(dc023)反向
d$cesd_valid_items <- rowSums(!is.na(CD))
d$depression_score_strict <- ifelse(d$cesd_valid_items == 10, rowSums(CD), NA_real_)
d$depression_score <- ifelse(d$cesd_valid_items >= 8, rowMeans(CD, na.rm = TRUE) * 10, NA_real_)
d$depression_level <- factor(ifelse(is.na(d$depression_score), NA,
                             ifelse(d$depression_score < 10, "None/mild",
                             ifelse(d$depression_score < 20, "Moderate", "Severe"))),
                             levels = c("None/mild","Moderate","Severe"))
add_def("depression_score", "CES-D-10 总分 0-30；1-4 计 0-3，第5/8题反向；≥8 题有效按均值折算为 10 题",
        "dc016-dc025", "0-30", "10 题齐全严格口径见 depression_score_strict")
add_def("depression_level", "抑郁分级 0-9 / 10-19 / >=20", "depression_score", "3 levels")

# ------------------------------------------------------------ 睡眠 / 吸烟 / 饮酒 ----
ns <- num(d$da030); ns[ns < 0 | ns > 24] <- NA
np <- num(d$da031); np[np < 0 | np > 300] <- NA
d$night_sleep_hours <- ns
d$nap_minutes <- np
d$nap_hours <- np / 60
d$total_sleep_hours <- ifelse(is.na(ns) | is.na(np), NA_real_, ns + np/60)
d$sleep_duration_cat <- factor(ifelse(is.na(d$total_sleep_hours), NA,
                              ifelse(d$total_sleep_hours < 6, "Short (<6h)",
                              ifelse(d$total_sleep_hours <= 8, "Normal (6-8h)", "Long (>8h)"))),
                              levels = c("Short (<6h)","Normal (6-8h)","Long (>8h)"))
add_def("total_sleep_hours", "夜间睡眠(小时) + 午睡(分钟/60)", "da030, da031", "0-24 h", "da030 -1 与 >24 视为 NA")

a46 <- num(d$da046); a47 <- num(d$da047)
d$smoking_status <- ifelse(!is.na(a47) & a47 == 1, "Current",
                    ifelse(!is.na(a47) & a47 == 2, "Former",
                    ifelse((!is.na(a47) & a47 == 3) | (!is.na(a46) & a46 == 2), "Never", NA)))
d$smoking_status <- factor(d$smoking_status, levels = c("Never","Former","Current"))
d$cigarettes_per_day <- ifelse(d$smoking_status == "Current", num(d$da050_1),
                        ifelse(d$smoking_status == "Former", num(d$da050_2), 0))
add_def("smoking_status", "吸烟状态：当前/已戒/从不",
        "da047(1 仍吸 2 已戒 3 从未) 与 da046(1 吸过 2 否) 合并；代理问卷直接答 da047",
        "Never / Former / Current")

a51 <- num(d$da051)
d$drinking_status <- factor(ifelse(is.na(a51), NA,
                            ifelse(a51 == 1, ">=1/month", ifelse(a51 == 2, "<1/month", "None"))),
                            levels = c("None","<1/month",">=1/month"))
d$drink_frequency <- num(d$da052)
add_def("drinking_status", "饮酒频率 3 类", "da051", "None / <1/month / >=1/month")

# ------------------------------------------------------------------ 生活方式 ----
d$unhealthy_smoking <- as.integer(d$smoking_status == "Current")
d$unhealthy_drinking <- as.integer(d$drinking_status == ">=1/month")
d$unhealthy_sleep <- as.integer(ifelse(is.na(d$total_sleep_hours), NA,
                                d$total_sleep_hours < 6 | d$total_sleep_hours > 8))
d$unhealthy_lifestyle_score <- ifelse(is.na(d$unhealthy_smoking) | is.na(d$unhealthy_drinking) |
                                      is.na(d$unhealthy_sleep), NA_integer_,
                              d$unhealthy_smoking + d$unhealthy_drinking + d$unhealthy_sleep)
add_def("unhealthy_lifestyle_score",
        "0-3 计分：当前吸烟 + 每月饮酒≥1次 + 睡眠<6或>8小时",
        "smoking_status, drinking_status, total_sleep_hours", "0-3",
        "三成分均为二分类，缺失任一项则 NA")

# ------------------------------------------------------------------ 抽样设计 ----
d$weight <- num(d$INDV_weight_ad2)
d$psu <- as.character(d$communityID)
add_def("weight/psu", "个体权重与社区(PSU)", "INDV_weight_ad2 / communityID", "-")

save_csv(DEF, P3("02_variable_definitions.csv"))
log_msg("变量定义表: %d 行", nrow(DEF))

# 派生变量缺失概览
dv <- c("age","gender","education_level","marital_status","hukou","rural",
        "hypertension","dyslipidemia","diabetes","stroke","psychiatric","memory_disease",
        "cognition_score","cog_core_complete","cog_valid_items",
        "physical_activity","pa_valid","physical_activity_level",
        "depression_score","cesd_valid_items","depression_level",
        "night_sleep_hours","nap_minutes","total_sleep_hours","sleep_duration_cat",
        "smoking_status","drinking_status","unhealthy_lifestyle_score")
ov <- data.frame(variable = dv,
                 n_missing = sapply(dv, function(v) sum(is.na(d[[v]]))),
                 pct_missing = round(100 * sapply(dv, function(v) mean(is.na(d[[v]]))), 2),
                 stringsAsFactors = FALSE)
print(ov, row.names = FALSE)
save_csv(ov, P3("02_derived_missing_overview.csv"))
saveRDS(d, P3("cohort_derived.rds"))
log_msg("保存 cohort_derived.rds (%d 行 x %d 列)", nrow(d), ncol(d))
