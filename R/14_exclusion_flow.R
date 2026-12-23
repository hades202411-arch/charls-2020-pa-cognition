# ==============================================================================
# 14_exclusion_flow.R —— 纳排标准的具体定义与逐步计算过程（本流水线核心）
# ------------------------------------------------------------------------------
# 论文 Methods 2.1 声称的顺序排除（19,395 起点）：
#   (1) 核心人口学信息缺失                     n=1,583
#   (2) 自报严重合并症/危重疾病                n=583
#   (3) 记忆相关疾病                          n=847
#   (4) 中风                                  n=1,045
#   (5) 年龄 <45                              n=87
#   (6) 关键研究变量缺失 (PA/抑郁/生活方式等)   n=5,409
#   19,395 - 1,583 - 583 - 847 - 1,045 - 87 - 5,409 = 9,841  （算术完全闭合）
#
# 关键方法：论文没有披露"哪道题、什么编码"算作排除。因此先把 6 条文字标准
# 全部展开为候选子条件，逐一计算"命中数 / 误伤论文纳入者数"，只把
# **误伤=0 的安全子条件**纳入可执行标准 cond[[s]]，其余列入安全性审计表。
#
# 两条互补线索：
#   [A] 标准复现线：在全体 19,395 人上严格顺序执行 cond[[s]]，报告每步实际排除数
#       及与论文声称数之差；因只用安全条件，不会误排任何论文纳入者。
#   [B] 金标准归因线：以 health_data.xlsx 之外的 9,554 人为全集，按同一优先级
#       互斥归因，输出可逐人核查的 ID 清单。
# 输出：exclusion_flow.csv, criterion_safety_audit.csv, step_condition_breakdown.csv,
#       exclusion_attribution.csv, gold_comparison.csv,
#       ids/excluded_step*_ids.csv, ids/attributed_exclusions.csv,
#       ids/rebuild_vs_gold_differences.csv
# ==============================================================================
source("./R/10_setup_repro.R")
d <- readRDS(file.path(DIR_OUT,"cohort_derived.rds"))

# 论文分析数据来自五波融合长表（L2），把纳排相关的长表疾病/人口学标志并入
w5 <- data.table::fread(file.path(DIR_DATA,"wave5_utf8.csv"), encoding="UTF-8",
        colClasses=list(character=c("ID","householdID","communityID")),
        select=c("ID","hukou2","hukou4","marital","education","stroke","memory_disease",
                 "cancer","heart","hypertension","diabetes","dyslipidemia",
                 "cognition21","cesd30","night_sleep","smoking","drinking",
                 "pa_vig_days","pa_mod_days","pa_light_days"))
w5$ID <- as.character(w5$ID)
names(w5)[-1] <- paste0("L2_", names(w5)[-1])
d <- merge(d, w5, by="ID", all.x=TRUE, suffixes=c("","_L2"))
stopifnot(nrow(d)==19395)
N <- nrow(d)
TF <- function(x) { x <- !is.na(x) & x; x }   # 把 NA 统一视为 FALSE

log_msg("\n================ 14. 纳排流程 ================")
log_msg("论文算术闭合校验: 19395 - (1583+583+847+1045+87+5409) = %d",
        19395-sum(c(1583,583,847,1045,87,5409)))

# ------------------------------------------------------------------------------
# 6 条标准的候选子条件（变量名 + 编码 + 逻辑表达式，全部可单独计数）
# ------------------------------------------------------------------------------
parts <- list()

parts[[1]] <- list(                       # STEP 1 核心人口学信息缺失/不可用
  "age 缺失 (融合版补充后)"                = is.na(d$age),
  "gender 缺失 (ba001)"                    = is.na(d$gender),
  "hukou 缺失 (ba009)"                     = is.na(d$hukou),
  "居住地缺失 (ba008)"                      = is.na(d$rural),
  "婚姻缺失 (ba011)"                        = is.na(d$marital_status),
  "教育缺失 (ba010/zredu)"                  = is.na(d$education),
  "户口2分类缺失 (L2_hukou2)"                = is.na(num(d$L2_hukou2)),
  "婚姻为不可解释编码 7/8 (L2_marital)"      = TF(num(d$L2_marital) %in% c(7,8)),
  "教育为其他类 4 (L2_education)"            = TF(num(d$L2_education)==4))

parts[[2]] <- list(                       # STEP 2 严重合并症/危重疾病
  "L2_cancer==1 (癌症)"                     = TF(num(d$L2_cancer)==1),
  "L2_heart==1 (心脏病)"                    = TF(num(d$L2_heart)==1),
  "da003_4_==1 (癌症)"                      = TF(num(d$da003_4_)==1),
  "da003_5_==1 (慢性肺病)"                   = TF(num(d$da003_5_)==1),
  "da003_6_==1 (肝病)"                      = TF(num(d$da003_6_)==1),
  "da003_7_==1 (心脏病)"                    = TF(num(d$da003_7_)==1),
  "da003_9_==1 (肾病)"                      = TF(num(d$da003_9_)==1),
  "da003_11_==1 (情感/精神问题)"              = TF(num(d$da003_11_)==1),
  "da003_13_==1 (关节炎/风湿)"                = TF(num(d$da003_13_)==1))

parts[[3]] <- list(                       # STEP 3 记忆相关疾病
  "L2_memory_disease==1"                    = TF(num(d$L2_memory_disease)==1),
  "da003_12_==1 (记忆相关疾病)"              = TF(num(d$da003_12_)==1))

parts[[4]] <- list(                       # STEP 4 中风
  "L2_stroke==1"                            = TF(num(d$L2_stroke)==1),
  "da003_8_==1 (中风)"                      = TF(num(d$da003_8_)==1))

parts[[5]] <- list("age < 45 (融合版补充后)" = TF(!is.na(d$age) & d$age<45))

parts[[6]] <- list(                       # STEP 6 关键研究变量任一缺失
  "PA 原始题不全 (pa_bin1/2/3 任一缺失)"      = apply(is.na(d[,c("pa_bin1","pa_bin2","pa_bin3")]),1,any),
  "PA 天数题不全"                             = apply(is.na(d[,c("pa_days1","pa_days2","pa_days3")]),1,any),
  "physical_activity 缺失"                    = is.na(d$physical_activity),
  "CES-D-10 未满 10 题有效"                    = d$cesd_valid_items<10,
  "L2_cesd30 缺失"                            = is.na(num(d$L2_cesd30)),
  "L2_cognition21 缺失"                       = is.na(num(d$L2_cognition21)),
  "认知原始题缺失 (dc001)"                     = is.na(num(d$dc001)),
  "认知原始题缺失 (dc009)"                     = is.na(num(d$dc009)),
  "夜间睡眠缺失 (da030)"                       = is.na(d$night_sleep_hours),
  "午睡缺失 (da031)"                           = is.na(d$nap_hours),
  "sleep 评分缺失"                             = is.na(d$sleep),
  "饮酒频次缺失 (da051)"                       = is.na(num(d$da051)),
  "unhealthy_lifestyle_score 缺失"             = is.na(d$unhealthy_lifestyle_score),
  "L2_smoking 缺失"                           = is.na(num(d$L2_smoking)),
  "L2_drinking 缺失"                          = is.na(num(d$L2_drinking)),
  "L2_night_sleep 缺失"                       = is.na(num(d$L2_night_sleep)),
  "L2_pa_vig_days 缺失"                       = is.na(num(d$L2_pa_vig_days)),
  "L2_pa_mod_days 缺失"                       = is.na(num(d$L2_pa_mod_days)),
  "L2_pa_light_days 缺失"                     = is.na(num(d$L2_pa_light_days)))

labels <- c("核心人口学信息缺失/不可用 (age/sex/residential area)",
            "自报严重合并症或危重疾病", "记忆相关疾病", "中风",
            "年龄 <45 岁", "关键研究变量任一缺失 (PA/抑郁/认知/生活方式)")
paper  <- c(1583,583,847,1045,87,5409)

# ------------------- 条件安全性审计：误伤论文纳入者的子条件被剔除 --------------
safety <- data.frame(); safe_parts <- list()
for (s in 1:6) {
  keep <- c()
  for (nm in names(parts[[s]])) {
    p <- TF(parts[[s]][[nm]])
    nflag <- sum(p); nwrong <- sum(p & d$in_gold)
    safety <- rbind(safety, data.frame(
      step=s, subcriterion=nm, n_flagged=nflag,
      n_gold_included_flagged=nwrong,
      n_gold_excluded_flagged=nflag-nwrong,
      used_in_repro = nwrong==0, stringsAsFactors=FALSE))
    if (nwrong==0) keep <- c(keep,nm)
  }
  safe_parts[[s]] <- parts[[s]][keep]
  log_msg("  STEP %d 候选子条件 %2d 个 -> 安全(0 误伤) %2d 个", s, length(parts[[s]]), length(keep))
}
write.csv(safety, file.path(DIR_OUT,"criterion_safety_audit.csv"), row.names=FALSE)
cond <- lapply(safe_parts, function(p) if (length(p)) TF(Reduce(`|`, p)) else rep(FALSE,N))
cat("\n---- 被剔除的子条件（会误伤论文纳入者，说明论文标准并非如此定义）----\n")
print(subset(safety, !used_in_repro, select=c(step,subcriterion,n_flagged,n_gold_included_flagged)), row.names=FALSE)

# ------------------------------------------------------------------------------
# [A] 标准复现线：严格顺序执行（只用安全条件，故 0 误伤）
# ------------------------------------------------------------------------------
cat("\n---------------- [A] 标准复现线（严格顺序） ----------------\n")
flow <- data.frame(); breakdown <- data.frame()
remaining <- rep(TRUE, N)
for (s in 1:6) {
  co <- cond[[s]] & remaining
  nb <- sum(remaining); ne <- sum(co)
  df <- data.frame(step=s, criterion=labels[s], n_before=nb, n_excluded=ne,
                   n_after=nb-ne, paper_n=paper[s], diff_from_paper=ne-paper[s],
                   pct_of_before=round(100*ne/nb,2), stringsAsFactors=FALSE)
  flow <- rbind(flow, df)
  log_msg("[A STEP %s] %-52s 排除 %5d / %5d -> 剩余 %5d (论文 %d, 差 %+d)",
          s, labels[s], ne, nb, nb-ne, paper[s], ne-paper[s])
  for (nm in names(parts[[s]])) {
    p <- TF(parts[[s]][[nm]]) & remaining
    breakdown <- rbind(breakdown, data.frame(step=s, subcriterion=nm,
      n_flagged=sum(p), n_newly_excluded=sum(p & co),
      n_gold_included_flagged=sum(p & d$in_gold),
      used_in_repro=nm %in% names(safe_parts[[s]]), stringsAsFactors=FALSE))
  }
  save_excluded_ids(s, d, co, reason_cols=c("age","gender","hukou","rural","marital_status",
      "education","L2_stroke","L2_memory_disease","L2_cancer","L2_heart",
      "physical_activity","depression_score","unhealthy_lifestyle_score","in_gold"))
  remaining <- remaining & !co
}
cat("\n[A] 最终剩余:",sum(remaining)," | 金标准 9,841 | 完全一致:",
    all(remaining==d$in_gold),"\n")
cm <- table(rebuilt=ifelse(remaining,"kept","excluded"),
            gold=ifelse(d$in_gold,"kept","excluded"))
cat("[A] 混淆矩阵:\n"); print(cm)
write.csv(as.data.frame(cm), file.path(DIR_OUT,"gold_comparison.csv"), row.names=FALSE)
write.csv(flow, file.path(DIR_OUT,"exclusion_flow.csv"), row.names=FALSE)
write.csv(breakdown, file.path(DIR_OUT,"step_condition_breakdown.csv"), row.names=FALSE)
diff <- d[remaining != d$in_gold, c("ID","age","gender","hukou","education","L2_stroke",
          "L2_memory_disease","L2_cancer","L2_heart","physical_activity","depression_score",
          "cognition21","unhealthy_lifestyle_score","in_gold")]
diff$rebuilt_kept <- remaining[remaining != d$in_gold]
write.csv(diff, file.path(DIR_IDS,"rebuild_vs_gold_differences.csv"), row.names=FALSE)
log_msg("差异 ID 清单: ids/rebuild_vs_gold_differences.csv (%d 人)", nrow(diff))

# ------------------------------------------------------------------------------
# [B] 金标准归因线：把 9,554 名被排除者按同一优先级归入唯一一步
# ------------------------------------------------------------------------------
cat("\n---------------- [B] 金标准归因线（互斥归因） ----------------\n")
E <- !d$in_gold
attr_step <- rep(NA_integer_, N); attr_cond <- rep(NA_character_, N)
avail <- E
for (s in 1:5) {
  sel <- which(avail & cond[[s]])
  attr_step[sel] <- s
  for (nm in names(safe_parts[[s]])) {
    hit <- sel[which(TF(safe_parts[[s]][[nm]])[sel])]
    hit <- hit[is.na(attr_cond[hit])]
    attr_cond[hit] <- nm
  }
  avail[sel] <- FALSE
  log_msg("  归因 STEP %d %-52s : %5d 人 (论文 %d, 差 %+d)",
          s, labels[s], length(sel), paper[s], length(sel)-paper[s])
}
attr_step[avail] <- 6
attr_cond[is.na(attr_cond) & attr_step==6] <- "无上述命中 -> 归入关键变量缺失/其他"
log_msg("  归因 STEP 6 %-52s : %5d 人 (论文 %d, 差 %+d)",
        labels[6], sum(avail), paper[6], sum(avail)-paper[6])

att <- data.frame(step=1:6, criterion=labels,
  attributed_n=as.integer(sapply(1:6, function(s) sum(attr_step==s, na.rm=TRUE))),
  paper_n=as.integer(paper), stringsAsFactors=FALSE)
att$diff <- att$attributed_n - att$paper_n
cat("\n---- 归因结果 vs 论文声称 ----\n"); print(att, row.names=FALSE)
write.csv(att, file.path(DIR_OUT,"exclusion_attribution.csv"), row.names=FALSE)
A <- data.frame(ID=d$ID[E], step=attr_step[E], reason=attr_cond[E],
  age=d$age[E], gender=d$gender[E], hukou=d$hukou[E], education=d$education[E],
  in_module_HSF=d$src_HSF[E], L2_stroke=d$L2_stroke[E],
  L2_memory_disease=d$L2_memory_disease[E], L2_cancer=d$L2_cancer[E],
  L2_heart=d$L2_heart[E], cesd_valid_items=d$cesd_valid_items[E],
  physical_activity=d$physical_activity[E], stringsAsFactors=FALSE)
write.csv(A, file.path(DIR_IDS,"attributed_exclusions.csv"), row.names=FALSE)
log_msg("保存: ids/attributed_exclusions.csv (%d 人，含逐步归因与命中条件)", nrow(A))
log_msg("保存: exclusion_flow.csv / criterion_safety_audit.csv / step_condition_breakdown.csv / exclusion_attribution.csv / gold_comparison.csv")

d$attr_step <- attr_step; d$attr_reason <- attr_cond; d$rebuilt_keep <- remaining
saveRDS(d, file.path(DIR_OUT,"cohort_with_flow.rds"))
