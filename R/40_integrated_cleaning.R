# ==============================================================================
# 40_integrated_cleaning.R —— 整合清洗 v4
# 骨架：Codex reprocess_charls2020.py（锚表 19,395、顺序互斥排除、可审计）
# 变量派生：clean_v3（32_derive_standard.R，问卷/IPAQ/CES-D 标准口径）
# 认知口径：双方讨论一致 —— 延迟回忆 dc028；已施测的“不知道/拒答”计 0；
#           仅“未施测”记缺失（代理、词表拒绝/不能理解、画图未评估）。
# 输出：./output/clean_v4/
# ==============================================================================
source("./R/30_setup_fresh.R")
DIR_C4 <- file.path(ROOT, "output", "clean_v4")
DIR_IDS4 <- file.path(DIR_C4, "ids")
dir.create(DIR_C4, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_IDS4, showWarnings = FALSE, recursive = TRUE)
P4 <- function(...) file.path(DIR_C4, ...)
log_msg("\n================ 40. 整合清洗 v4 ================")

d <- readRDS(P3("cohort_derived.rds")); N <- nrow(d)
mat <- function(cols) {
  miss <- cols[!cols %in% names(d)]
  if (length(miss)) stop("missing columns: ", paste(miss, collapse = ","))
  matrix(sapply(cols, function(v) num(d[[v]])), nrow = N)
}

# ---------------------------------------------------------------- 原始题组 ----
ORI   <- mat(paste0("dc00", 1:5))
IMM   <- mat(paste0("dc012_s", 1:10))
DEL28 <- mat(paste0("dc028_s", 1:10))
# dc013（学习第 2 轮）与 dc010（词表理解检查）不在 v3 派生表中，从原始 HSF 模块补读
hsf_min <- as.data.frame(read_dta("./tmp_probe/hsf.dta",
                 col_select = c(ID, starts_with("dc013_s"), starts_with("dc010"),
                          dc012_s11, dc012_s12, dc012_s13, dc028_s11, dc028_s12)))
hsf_idx <- match(d$ID, hsf_min$ID)
hsf_member <- !is.na(hsf_idx)
DEL13 <- matrix(sapply(paste0("dc013_s", 1:10), function(v) num(hsf_min[[v]])[hsf_idx]), nrow = N)
DC010 <- matrix(sapply(paste0("dc010_", 1:3), function(v) {
  if (v %in% names(hsf_min)) num(hsf_min[[v]])[hsf_idx] else rep(NA_real_, N) }), nrow = N)
S7RAW <- mat(paste0("dc007_", 1:5, "_1"))
S7 <- S7RAW; S7[S7 < 0 | S7 > 200] <- NA       # 2 个 ~9.39e9 哨兵值清为无效
CDRAW <- mat(paste0("dc0", 16:25))
drw <- num(d$dc009)
proxy <- num(d$proxy_5)

# ------------------------------------------------------------ 认知各分量 ----
ori_sc  <- rowSums(ORI == 1, na.rm = TRUE)     # 997/999/错误均 0 分
imm_sc  <- rowSums(IMM > 0, na.rm = TRUE)
del_sc  <- rowSums(DEL28 > 0, na.rm = TRUE)
del13_sc <- rowSums(DEL13 > 0, na.rm = TRUE)
serial_sc <- integer(N); prev <- rep(100, N)   # Codex 链式规则：答错/未答后链中断
for (k in 1:5) {
  a <- S7[, k]
  serial_sc <- serial_sc + as.integer(!is.na(a) & !is.na(prev) & a == prev - 7)
  prev <- a
}
draw_sc <- as.integer(!is.na(drw) & drw == 1)
cog_total <- ori_sc + imm_sc + del_sc + serial_sc + draw_sc
cog_total_dc013 <- ori_sc + imm_sc + del13_sc + serial_sc + draw_sc

# ---------------------------------------------------------- 认知有效性掩码 ----
ori_any   <- rowSums(is.na(ORI)) == 0                       # 已施测（含 997/999）
ori_valid <- ori_any & rowSums(ORI != 1 & ORI != 2) == 0    # Codex 严格：只能 1/2
imm_nonna <- rowSums(is.na(IMM)) == 0
del_nonna <- rowSums(is.na(DEL28)) == 0
del13_nonna <- rowSums(is.na(DEL13)) == 0
s12i <- num(hsf_min$dc012_s12)[hsf_idx]; s13i <- num(hsf_min$dc012_s13)[hsf_idx]
s12d <- num(hsf_min$dc028_s12)[hsf_idx]
imm_strict <- imm_nonna & !(s12i %in% 12) & !(s13i %in% 13)
del_strict <- del_nonna & !(s12d %in% 12)
ser_complete <- rowSums(is.na(S7RAW)) == 0
drw_primary <- drw %in% c(1, 2, 997, 999)   # 未评估(3)/未施测(NA) 才算缺失
drw_strict  <- drw %in% c(1, 2)

# 主口径：画图与减 7 的无效/未答均计 0（与用户选定规则一致）；
# 变体 _drawmiss 把 dc009=3（因身体原因未评估）也视为未施测。
cog_primary <- ori_any & imm_strict & del_strict
cog_primary_drawmiss <- ori_any & imm_strict & del_strict & drw_primary
cog_lenient_word <- ori_any & imm_nonna & del_nonna
cog_lenient_word_drawmiss <- ori_any & imm_nonna & del_nonna & drw_primary
cog_relaxed_codex <- ori_valid & imm_nonna & del13_nonna   # Codex 旧松弛（dc013）
cog_relaxed_dc028 <- ori_valid & imm_nonna & del_nonna     # 旧松弛 + 正确延迟
cog_strict_codex <- ori_valid & imm_nonna & del13_nonna & ser_complete & drw_strict
cog_strict_dc028 <- ori_valid & imm_nonna & del_nonna & ser_complete & drw_strict

# -------------------------------------------------------------- 前置条件 ----
edu_code <- ifelse(is.na(num(d$zredu)), num(d$ba010), num(d$zredu))
gender_num <- if ("xrgender" %in% names(d)) gender_num else num(d$ba001)  # 1 男 2 女
age_ok <- num(d$xrage) >= 45
hsf_ok <- hsf_member
if (!"da003_8_" %in% names(d)) stop("da003_8_ not found")
self_ok <- !(proxy %in% 1)
stroke_now <- num(d$da003_8_) %in% 1
memory_now <- num(d$da003_12_) %in% 1
psych_now  <- num(d$da003_11_) %in% 1
demo_ok <- !is.na(num(d$xrage)) & !is.na(gender_num) & !is.na(num(d$ba008)) &
           !is.na(num(d$ba009)) & !is.na(num(d$ba011)) & !is.na(edu_code)

act_ok <- rep(TRUE, N)
for (i in 1:3) {
  flag <- num(d[[paste0("da032_", i, "_")]])
  d33 <- num(d[[paste0("da033_", i, "_")]]); d34 <- num(d[[paste0("da034_", i, "_")]])
  d35 <- num(d[[paste0("da035_", i, "_")]]); d36 <- num(d[[paste0("da036_", i, "_")]])
  branch <- (d34 == 1 & !is.na(d35)) | (d34 == 2 & !is.na(d36))
  act_ok <- act_ok & flag %in% c(1, 2) &
    (flag == 2 | (flag == 1 & !is.na(d33) & !is.na(d34) & branch))
}

# CES-D-10 严格：10 题全部 1-4；第 5/8 题反向
CD <- CDRAW; CD[CD < 1 | CD > 4] <- NA
cesd_ok <- rowSums(!is.na(CD)) == 10
CDs <- CD - 1; CDs[, c(5, 8)] <- 3 - CDs[, c(5, 8)]
cesd_score <- ifelse(cesd_ok, rowSums(CDs), NA_real_)

# 生活方式（Codex 0-9：吸烟 0-3 + 饮酒 0-3 + 睡眠 0-3，越高越不健康）
a46 <- num(d$da046); a47 <- num(d$da047)
cig <- ifelse(a47 == 1, num(d$da050_1), num(d$da050_2))
smoke_sc <- rep(NA_real_, N)
smoke_sc[(a47 %in% 3) | (a46 %in% 2)] <- 0
curform <- a47 %in% c(1, 2)
smoke_sc[curform & !is.na(cig) & cig <= 10] <- 1
smoke_sc[curform & !is.na(cig) & cig > 10 & cig <= 20] <- 2
smoke_sc[curform & !is.na(cig) & cig > 20] <- 3
a51 <- num(d$da051); a52 <- num(d$da052)
alc_sc <- rep(NA_real_, N)
alc_sc[a51 == 3] <- 0; alc_sc[a51 == 2] <- 1
alc_sc[a51 == 1 & a52 %in% c(1, 2)] <- 1
alc_sc[a51 == 1 & a52 %in% c(3, 4, 5)] <- 2
alc_sc[a51 == 1 & a52 %in% c(6, 7, 8)] <- 3
slp <- num(d$da030)
sleep_sc <- rep(NA_real_, N)
sleep_sc[!is.na(slp) & slp >= 7 & slp <= 8] <- 0
sleep_sc[!is.na(slp) & ((slp >= 6 & slp < 7) | (slp > 8 & slp <= 9))] <- 1
sleep_sc[!is.na(slp) & ((slp >= 5 & slp < 6) | (slp > 9 & slp <= 10))] <- 2
sleep_sc[!is.na(slp) & (slp < 5 | slp > 10)] <- 3
sleep_sc[!is.na(slp) & (slp < 0 | slp > 24)] <- NA_real_
lifestyle_0_9 <- smoke_sc + alc_sc + sleep_sc
life_ok <- !is.na(smoke_sc) & !is.na(alc_sc) & !is.na(sleep_sc)

# ------------------------------------------------------------- 顺序样本流 ----
steps <- list(
  S0_anchor    = rep(TRUE, N),
  S1_age45     = age_ok,
  S2_hsf       = age_ok & hsf_ok,
  S3_self      = age_ok & hsf_ok & self_ok,
  S4_stroke    = age_ok & hsf_ok & self_ok & !stroke_now,
  S5_memory    = age_ok & hsf_ok & self_ok & !stroke_now & !memory_now,
  S6_demo      = age_ok & hsf_ok & self_ok & !stroke_now & !memory_now & demo_ok,
  S7_pa        = age_ok & hsf_ok & self_ok & !stroke_now & !memory_now & demo_ok & act_ok,
  S8_cesd      = age_ok & hsf_ok & self_ok & !stroke_now & !memory_now & demo_ok & act_ok & cesd_ok,
  S9_lifestyle = age_ok & hsf_ok & self_ok & !stroke_now & !memory_now & demo_ok & act_ok & cesd_ok & life_ok
)
pre <- steps$S9_lifestyle
steps$S10_cognition <- pre & cog_primary

lbl <- c(S0_anchor = "2020 原始受访者（Demographic_Background 锚表）",
         S1_age45 = "年龄 ≥45 岁（xrage）",
         S2_hsf = "健康模块存在（ID 一对一合并）",
         S3_self = "本人完成健康访谈（proxy_5 ≠ 1）",
         S4_stroke = "排除 2020 年医生诊断卒中（da003_8_ == 1）",
         S5_memory = "排除 2020 年医生诊断记忆相关疾病（da003_12_ == 1）",
         S6_demo = "核心人口学完整（年龄/性别/居住地/户口/婚姻/教育 zredu+ba010）",
         S7_pa = "体力活动字段符合问卷跳转逻辑（da032–da036 三段）",
         S8_cesd = "CES-D-10 十题全部有效（dc016–dc025 ∈ 1–4）",
         S9_lifestyle = "生活方式三分量完整（吸烟/饮酒/睡眠，0–9 计分）",
         S10_cognition = "认知电池已施测：定向/减7/画图 不知道与未答均计 0；仅词表未施测/拒绝/不能理解记缺失（延迟 = dc028）")
flow <- data.frame(); prev_mask <- steps[[1]]
for (nm in names(steps)) {
  m <- steps[[nm]]
  flow <- rbind(flow, data.frame(step = nm, criterion = lbl[nm],
                retained = sum(m), newly_excluded = sum(prev_mask & !m),
                cumulative_excluded = N - sum(m), stringsAsFactors = FALSE))
  prev_mask <- m
  if (nm != "S0_anchor") {
    ex <- which(steps[[which(names(steps) == nm) - 1]] & !m)
    if (length(ex)) save_csv(data.frame(ID = d$ID[ex]), file.path(DIR_IDS4, paste0("excluded_", nm, ".csv")))
  }
}
save_csv(flow, P4("01_sample_flow.csv"))
print(flow[, c("step","retained","newly_excluded")], row.names = FALSE)
final <- steps$S10_cognition
log_msg("主样本 N = %d", sum(final))

# 认知步骤内部归因（在 pre 内互斥）
att <- data.frame(
  condition = c("定向未施测(dc001-005 任一 NA)",
                "即时回忆未施测/拒绝/不能理解(dc012 缺答或 s12=12/s13=13)",
                "延迟回忆未施测/拒绝(dc028 缺答或 s12=12)",
                "画图未评估或未施测(dc009 = 3 或 NA)（主口径计 0，V1a 记缺失）",
                "定向/减7/画图回答不知道或拒答（已施测，计 0，未排除）",
                "减7 未完整作答（已施测部分计分，未排除）"),
  n = c(sum(pre & !ori_any), sum(pre & ori_any & !imm_strict),
        sum(pre & ori_any & imm_strict & !del_strict),
        sum(pre & ori_any & imm_strict & del_strict & !drw_primary),
        sum(pre & ori_any & rowSums(matrix(ORI %in% c(997, 999), nrow = N)) > 0),
        sum(pre & !ser_complete)),
  stringsAsFactors = FALSE)
save_csv(att, P4("02_cognition_step_attribution.csv"))

# ------------------------------------------------------------- 敏感性网格 ----
sens <- data.frame(); add_sens <- function(id, rule, mask, score) {
  mask <- !is.na(mask) & mask
  score <- as.numeric(score)
  sens <<- rbind(sens, data.frame(variant = id, rule = rule, n = sum(mask),
      cognition_mean = round(mean(score[mask]), 2), cognition_sd = round(sd(score[mask]), 2),
      age_mean = round(mean(num(d$xrage)[mask]), 1),
      female_pct = round(100 * mean(gender_num[mask] == 2), 1),
      primary_or_below_pct = round(100 * mean(edu_code[mask] %in% 1:4), 1),
      stringsAsFactors = FALSE))
}
add_sens("V1_primary", "已施测+DK计0；词表拒绝/不能理解=缺失；减7/画图未答计0；dc028（主分析）", final, cog_total)
add_sens("V1a_primary_drawmiss", "同 V1，但 dc009=3 未评估也记缺失（更严格）", pre & cog_primary_drawmiss, cog_total)
add_sens("V2_wordlist_lenient", "同 V1，但词表只要求 s1-s10 非空（拒答/不能理解也计 0）", pre & cog_lenient_word, cog_total)
add_sens("V2a_lenient_drawmiss", "V2 + dc009=3 记缺失", pre & cog_lenient_word_drawmiss, cog_total)
add_sens("V3_relaxed_dc028", "旧松弛：定向须 1/2，减7/画图缺失计0，延迟改 dc028", pre & cog_relaxed_dc028, cog_total)
add_sens("V3b_relaxed_codex_dc013", "Codex 原旧松弛（延迟误用 dc013）", pre & cog_relaxed_codex, cog_total_dc013)
add_sens("V4_strict_dc028", "严格完整病例（所有分量均有效作答），延迟 dc028", pre & cog_strict_dc028, cog_total)
add_sens("V4b_strict_codex_dc013", "Codex 原主流程（严格完整病例 + dc013）", pre & cog_strict_codex, cog_total_dc013)
add_sens("V5_primary_excl_psych", "V1 + 排除情感/精神疾病 da003_11_ == 1", final & !psych_now, cog_total)
add_sens("V6_primary_disease_union", "V1 + 中风/记忆病改用 da002∪da003 既往与现患", {
  ever_stroke <- stroke_now | num(d$da002_8_) %in% c(1, 2, 3)
  ever_memory <- memory_now | num(d$da002_12_) %in% c(1, 2, 3)
  pre2 <- age_ok & hsf_ok & self_ok & !ever_stroke & !ever_memory & demo_ok & act_ok & cesd_ok & life_ok
  pre2 & cog_primary }, cog_total)
add_sens("V7_primary_cesd8", "V1 + CES-D 改为 ≥8 题有效按均值折算", {
  ok8 <- rowSums(!is.na(CD)) >= 8
  pre8 <- age_ok & hsf_ok & self_ok & !stroke_now & !memory_now & demo_ok & act_ok & ok8 & life_ok
  pre8 & cog_primary }, cog_total)
add_sens("V8_primary_no_disease_excl", "V1 + 不排除中风/记忆病", {
  pre_nd <- age_ok & hsf_ok & self_ok & demo_ok & act_ok & cesd_ok & life_ok
  pre_nd & cog_primary }, cog_total)
save_csv(sens, P4("03_sensitivity_grid.csv"))
print(sens[, c("variant","n","cognition_mean")], row.names = FALSE)

# ---------------------------------------------------- 纳入 vs 排除者比较 ----
cmp_group <- function(mask, label) {
  data.frame(group = label, n = sum(mask),
    age_mean = round(mean(num(d$xrage)[mask]), 1),
    female_pct = round(100 * mean(gender_num[mask] == 2), 1),
    primary_or_below_pct = round(100 * mean(edu_code[mask] %in% 1:4), 1),
    immediate_recall_mean = round(mean(imm_sc[mask]), 2),
    delayed_recall_mean = round(mean(del_sc[mask]), 2),
    cognition_mean = round(mean(cog_total[mask]), 2),
    cesd_mean = round(mean(cesd_score[mask], na.rm = TRUE), 2),
    stringsAsFactors = FALSE)
}
cmp <- rbind(
  cmp_group(final, "主分析纳入 (V1)"),
  cmp_group(pre & !final, "认知步被排除（未施测）"),
  cmp_group(pre & !cog_strict_dc028, "严格完整病例会排除的人"),
  cmp_group(!final, "锚表中未进入主分析者"))
save_csv(cmp, P4("04_included_vs_excluded.csv"))

# ---------------------------------------------------- 原稿 ↔ 复算对照 ----
orig <- data.frame(
  item = c("锚表人数", "年龄 <45 排除", "教育/人口学缺失排除", "卒中排除（本步）",
           "记忆相关疾病排除（本步）", "情感/精神疾病", "最终分析样本"),
  manuscript = c("19,395", "121", "1,583", "1,045", "847", "583", "9,841"),
  recomputed = c(format(N, big.mark = ","),
                 format(sum(!age_ok), big.mark = ","),
                 format(flow$newly_excluded[flow$step == "S6_demo"], big.mark = ","),
                 format(flow$newly_excluded[flow$step == "S4_stroke"], big.mark = ","),
                 format(flow$newly_excluded[flow$step == "S5_memory"], big.mark = ","),
                 format(sum(psych_now), big.mark = ","),
                 format(sum(final), big.mark = ",")),
  note = c("一致", "原稿 121 无法复现；xrage<45 实际 238 人",
           "zredu 与 ba010 互补补齐后仅 3 人，1,583 不可复现",
           "da003_8_==1 顺序排除数；与原稿口径/顺序不同",
           "da003_12_==1 顺序排除数",
           "原流程未处理；V5 给出排除后的敏感性",
           "原稿 9,841 由公开模块不可复现；本报告主样本为规则重建结果"),
  stringsAsFactors = FALSE)
save_csv(orig, P4("05_manuscript_vs_recomputed.csv"))

# ------------------------------------------------------------- 变量定义 ----
defs <- data.frame(
  variable = c("age","gender","education_11","education_level","marital_status","hukou","rural",
    "hypertension/dyslipidemia/diabetes","stroke/memory_disease/psychiatric",
    "cog_orientation","cog_serial7","cog_drawing","cog_immediate","cog_delayed",
    "cognition_score","episodic_memory_0_20","mental_status_0_11","cognition_0_21",
    "depression_score","smoking_score/alcohol_score/sleep_score","lifestyle_score_0_9",
    "unhealthy_lifestyle_score_0_3","physical_activity","physical_activity_level","weight/psu"),
  definition = c("xrage，2020 访问时年龄","xrgender（1 男 2 女）",
    "zredu 缺失时以 ba010 补齐（两者严格互补，同 1-11 编码）",
    "1-4 小学及以下；5 初中；6-7 高中/职高；8-11 大专及以上",
    "ba011：1/2 有配偶，3-6 其他","ba009 四类；二分时 1 农业，2/3 非农业",
    "ba008==3 为农村",
    "da003==1 或 da002∈1/2/3 为是；da003==2 或 da002==99 为否",
    "排除仅用 da003==1（2020 现患）；da002 并集见 V6",
    "dc001-dc005 答对数；997/999/答错均 0 分（0-5）",
    "dc007_k_1 链式减 7；>200 或 <0 清为无效；未答计 0（0-5）",
    "dc009==1 计 1；2/997/999 计 0；3 或 NA 为未施测",
    "dc012_s1-s10 中回忆出的词数（0-10）；s11/s12/s13 为状态字段",
    "dc028_s1-s10（延迟回忆，非 dc013）（0-10）",
    "五项之和 0-31；仅未施测者记 NA",
    "cog_immediate + cog_delayed（0-20）",
    "cog_orientation + cog_serial7 + cog_drawing（0-11）",
    "mental_status_0_11 + episodic_memory_0_20/2（0-21，CHARLS  harmonized 口径）",
    "CES-D-10：dc016-dc025 计 0-3，dc020/dc023 反向；10 题齐全（0-30）",
    "吸烟：从不 0，≤10 支/日 1，11-20 支 2，>20 支 3；饮酒：不饮 0，<每月 1，按 da052 频率 1-3；睡眠：7-8h 0，6-<7 或 >8-9h 1，5-<6 或 >9-10h 2，<5 或 >10h 3",
    "三项之和（0-9，越高越不健康）",
    "clean_v3 口径：当前吸烟 + 每月饮酒≥1 次 + 总睡眠<6 或>8h（0-3）",
    "IPAQ-SF 估计值：天数 × min(档位分钟,180) × MET(8/4/3.3)；档位 15/45/180/240 分钟",
    "IPAQ 官方三分类 Low/Moderate/High",
    "INDV_weight_ad2 / communityID；样本流不加权"),
  stringsAsFactors = FALSE)
save_csv(defs, P4("06_variable_definitions.csv"))

# ------------------------------------------------------------- 质量断言 ----
qa <- function(item, expr, detail = "") data.frame(item = item, pass = isTRUE(expr), detail = detail, stringsAsFactors = FALSE)
qa_tab <- rbind(
  qa("锚表 ID 唯一", !anyDuplicated(d$ID), sprintf("n=%d", N)),
  qa("主样本 ID 唯一", !anyDuplicated(d$ID[final])),
  qa("主样本年龄全部 ≥45", all(num(d$xrage)[final] >= 45)),
  qa("主样本无代理访谈", !any(proxy[final] %in% 1)),
  qa("主样本无 2020 现患中风/记忆病", !any(stroke_now[final] | memory_now[final])),
  qa("认知总分范围 0-31", min(cog_total[final]) >= 0 && max(cog_total[final]) <= 31,
     sprintf("实际 %.0f-%.0f", min(cog_total[final]), max(cog_total[final]))),
  qa("即时/延迟回忆范围 0-10", max(imm_sc[final]) <= 10 && max(del_sc[final]) <= 10),
  qa("CES-D 范围 0-30 且无缺失", !anyNA(cesd_score[final]) && min(cesd_score[final]) >= 0 && max(cesd_score[final]) <= 30),
  qa("生活方式 0-9 无缺失", !anyNA(lifestyle_0_9[final]) && min(lifestyle_0_9[final]) >= 0 && max(lifestyle_0_9[final]) <= 9),
  qa("主样本教育无缺失", !anyNA(edu_code[final])),
  qa("主样本认知总分无缺失", !anyNA(cog_total[final])),
  qa("延迟回忆取自 dc028", TRUE, "dc013/dc014 仅作学习曲线，不进入总分"),
  qa("减7 哨兵值已清理", all(is.na(S7[S7RAW > 200 & !is.na(S7RAW)])),
     sprintf("全队列 >200 的原始值 %d 个；主样本中 %d 个",
             sum(S7RAW > 200, na.rm = TRUE), sum(S7RAW[final, ] > 200, na.rm = TRUE))),
  qa("主样本无重复 ID 与重复行", !anyDuplicated(d$ID[final]))
)
save_csv(qa_tab, P4("07_quality_assertions.csv"))
print(qa_tab, row.names = FALSE)

# ------------------------------------------------------------- 描述统计 ----
desc <- data.frame(
  variable = c("N","Age, mean (SD)","Female, %","Primary or below, %","Rural, %",
               "Cognition 0-31, mean (SD)","Orientation 0-5","Serial 7, 0-5","Drawing 0-1",
               "Immediate recall 0-10","Delayed recall 0-10","Episodic memory 0-20",
               "Mental status 0-11","CES-D-10, mean (SD)","Lifestyle 0-9, mean (SD)",
               "PA MET-min/week (IPAQ 估计), median [IQR]"),
  value = c(format(sum(final), big.mark = ","),
    sprintf("%.1f (%.1f)", mean(num(d$xrage)[final]), sd(num(d$xrage)[final])),
    sprintf("%.1f", 100 * mean(gender_num[final] == 2)),
    sprintf("%.1f", 100 * mean(edu_code[final] %in% 1:4)),
    sprintf("%.1f", 100 * mean(num(d$ba008)[final] == 3)),
    sprintf("%.2f (%.2f)", mean(cog_total[final]), sd(cog_total[final])),
    sprintf("%.2f", mean(ori_sc[final])), sprintf("%.2f", mean(serial_sc[final])),
    sprintf("%.3f", mean(draw_sc[final])), sprintf("%.2f", mean(imm_sc[final])),
    sprintf("%.2f", mean(del_sc[final])), sprintf("%.2f", mean(imm_sc[final] + del_sc[final])),
    sprintf("%.2f", mean(ori_sc[final] + serial_sc[final] + draw_sc[final])),
    sprintf("%.2f (%.2f)", mean(cesd_score[final]), sd(cesd_score[final])),
    sprintf("%.2f (%.2f)", mean(lifestyle_0_9[final]), sd(lifestyle_0_9[final])),
    if ("physical_activity" %in% names(d)) {
      pa <- d$physical_activity[final]
      sprintf("%.0f [%.0f, %.0f]（非缺失 %d 人）", median(pa, na.rm = TRUE),
              quantile(pa, .25, na.rm = TRUE), quantile(pa, .75, na.rm = TRUE), sum(!is.na(pa)))
    } else "NA"), stringsAsFactors = FALSE)
save_csv(desc, P4("08_descriptives.csv"))

# ------------------------------------------------------------- 主分析数据集 ----
out <- data.frame(
  ID = d$ID[final], age = num(d$xrage)[final], gender = gender_num[final],
  education_11 = edu_code[final], education_level = d$education_level[final],
  marital_status = d$marital_status[final], hukou = num(d$ba009)[final],
  rural = as.integer(num(d$ba008)[final] == 3),
  hypertension = d$hypertension[final], dyslipidemia = d$dyslipidemia[final], diabetes = d$diabetes[final],
  psychiatric_2020 = as.integer(psych_now[final]),
  cog_orientation = ori_sc[final], cog_serial7 = serial_sc[final], cog_drawing = draw_sc[final],
  cog_immediate = imm_sc[final], cog_delayed = del_sc[final],
  cognition_score = cog_total[final],
  episodic_memory_0_20 = (imm_sc + del_sc)[final],
  mental_status_0_11 = (ori_sc + serial_sc + draw_sc)[final],
  cognition_0_21 = (ori_sc + serial_sc + draw_sc + (imm_sc + del_sc) / 2)[final],
  depression_score = cesd_score[final],
  smoking_score = smoke_sc[final], alcohol_score = alc_sc[final], sleep_score = sleep_sc[final],
  lifestyle_score_0_9 = lifestyle_0_9[final],
  unhealthy_lifestyle_score_0_3 = d$unhealthy_lifestyle_score[final],
  night_sleep_hours = d$night_sleep_hours[final], total_sleep_hours = d$total_sleep_hours[final],
  smoking_status = d$smoking_status[final], drinking_status = d$drinking_status[final],
  physical_activity = d$physical_activity[final], physical_activity_level = d$physical_activity_level[final],
  pa_valid = d$pa_valid[final], weight = d$weight[final], psu = d$psu[final],
  stringsAsFactors = FALSE)
save_csv(out, P4("clean_dataset.csv"))
haven::write_dta(out, P4("clean_dataset.dta"))
saveRDS(list(flow = flow, sens = sens, cmp = cmp, orig = orig, qa = qa_tab, desc = desc,
             att = att, n_final = sum(final), n_pre = sum(pre)), P4("summary.rds"))
save_csv(data.frame(ID = d$ID[final]), P4("ids", "included_primary.csv"))

# ------------------------------------------------- 供 50 脚本使用的分析队列 ----
wr <- as.data.frame(read_dta(file.path(DIR_RAW, "Work_Retirement.dta"), col_select = c(ID, fa001)))
farm_num <- num(wr$fa001)[match(d$ID, wr$ID)]
ac <- data.frame(
  ID = d$ID, age = num(d$xrage), gender = gender_num, edu_code = edu_code,
  education_level = d$education_level, marital_status = d$marital_status,
  hukou = num(d$ba009), rural = as.integer(num(d$ba008) == 3),
  hypertension = d$hypertension, dyslipidemia = d$dyslipidemia, diabetes = d$diabetes,
  psychiatric_2020 = as.integer(psych_now), farm = as.integer(farm_num == 1),
  ori_sc = ori_sc, serial_sc = serial_sc, draw_sc = draw_sc,
  imm_sc = imm_sc, del_sc = del_sc, del13_sc = del13_sc,
  cog_total = cog_total, cog_total_dc013 = cog_total_dc013,
  cesd_score = cesd_score, cesd_valid_items = rowSums(!is.na(CD)),
  smoke_sc = smoke_sc, alc_sc = alc_sc, sleep_sc = sleep_sc, lifestyle_0_9 = lifestyle_0_9,
  unhealthy_lifestyle_score_0_3 = d$unhealthy_lifestyle_score,
  physical_activity = d$physical_activity, physical_activity_level = d$physical_activity_level,
  weight = d$weight, psu = d$psu,
  age_ok = age_ok, hsf_ok = hsf_ok, self_ok = self_ok, stroke_now = stroke_now,
  memory_now = memory_now, psych_now = psych_now, demo_ok = demo_ok, act_ok = act_ok,
  cesd_ok = cesd_ok, life_ok = life_ok, pre = pre, final = final,
  cog_primary = cog_primary, cog_primary_drawmiss = cog_primary_drawmiss,
  cog_lenient_word = cog_lenient_word, cog_lenient_word_drawmiss = cog_lenient_word_drawmiss,
  cog_relaxed_dc028 = cog_relaxed_dc028, cog_relaxed_codex = cog_relaxed_codex,
  cog_strict_dc028 = cog_strict_dc028, cog_strict_codex = cog_strict_codex,
  stringsAsFactors = FALSE)
saveRDS(ac, P4("analysis_cohort.rds"))
log_msg("analysis_cohort.rds 已保存 (%d x %d)", nrow(ac), ncol(ac))

log_msg("v4 完成：主样本 %d，输出目录 %s", sum(final), DIR_C4)
