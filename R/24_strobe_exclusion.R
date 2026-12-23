# ==============================================================================
# 24_strobe_exclusion.R —— 纳排：R1-R6 互斥归因 + STROBE 流程 + 逐步 ID 清单 + SMD
# 原则：标准写成"哪道题、什么编码、为什么"；不按人数反推；顺序无关
# ==============================================================================
source("./R/20_init_contract.R")
log_msg("\n================ STROBE 纳排流程（R1-R6 互斥归因） ================")
d <- readRDS(P("cohort_flagged.rds")); N <- nrow(d); G <- d$in_gold == 1
stopifnot(N == 19395, sum(G) == 9841)

rules <- list(
  R1_age = list("age<45 (L2 fusion age)"=TF(d$age<45), "age missing"=is.na(d$age)),
  R2_neuro = list(
    "da003_12_==1 (memory)" = TF(num(d$da003_12_)==1),
    "L2_memory_disease==1"  = TF(num(d$L2_memory_disease)==1),
    "da003_8_==1 (stroke)"  = TF(num(d$da003_8_)==1),
    "L2_stroke==1"          = TF(num(d$L2_stroke)==1)),
  R3_psych = list("da003_11_==1 (psychiatric/emotional)" = TF(num(d$da003_11_)==1)),
  R4_cov   = list("core confounder missing" = d$cov_valid==0),
  R5_outcome = list("cog_valid_items<26 (B1)" = TF(d$cog_valid_items<26)),
  R6_complete = list(
    "PA invalid" = d$pa_valid==0,
    "lifestyle invalid" = d$lifestyle_valid==0,
    "CES-D <8 valid items (B1)" = TF(d$cesd_valid_items<8)))
OR <- function(p) if (length(p)) Reduce(`|`, p) else rep(FALSE,N)
RC <- lapply(rules, OR)
rlbl <- c(
  R1_age="Target population: age >=45 (five-wave-fusion age), age unavailable",
  R2_neuro="Organic brain disease: memory-related disease or stroke",
  R3_psych="Psychiatric / emotional problems (da003_11_)",
  R4_cov="Core confounders unavailable",
  R5_outcome="Outcome invalid: <26 valid cognition items",
  R6_complete="Complete case: exposure / lifestyle / CES-D invalid")

avail <- rep(TRUE,N); reason <- rep(NA_character_,N); hit <- rep(NA_character_,N)
flow <- data.frame()
for (r in names(RC)) {
  sel <- which(avail & RC[[r]]); nb <- sum(avail)
  reason[sel] <- r
  for (nm in names(rules[[r]])) {
    k <- sel[TF(rules[[r]][[nm]])[sel]]
    k <- k[is.na(hit[k])]; hit[k] <- nm
  }
  flow <- rbind(flow, data.frame(
    step=which(names(RC)==r), rule=r, criterion=rlbl[r],
    executable_definition=paste(names(rules[[r]]),collapse=" | "),
    n_before=nb, n_excluded=length(sel), n_after=nb-length(sel),
    pct_of_before=round(100*length(sel)/nb,2),
    n_gold_included_excluded=sum(G[sel]), stringsAsFactors=FALSE))
  log_msg("[%s] %-58s 排除 %5d / %5d -> %5d | 误伤论文纳入者 %d",
          r, rlbl[r], length(sel), nb, nb-length(sel), sum(G[sel]))
  dd <- d[sel, c("ID","age","age_source","gender","education_level","cog_valid_items",
                 "cesd_valid_items","da003_11_","da003_12_","da003_8_",
                 "L2_memory_disease","L2_stroke","physical_activity",
                 "unhealthy_lifestyle_score","in_gold")]
  dd$rule <- rep(r, nrow(dd)); dd$hit_condition <- hit[sel]
  save_csv(dd, file.path(DIR_IDS, paste0("excluded_",r,"_ids.csv")))
  avail[sel] <- FALSE
}
d$rec_reason <- reason; d$rec_hit <- hit; d$keep <- avail
save_csv(flow, P("04_STROBE_flow.csv"))
cat("\n---- STROBE 流程 ----\n"); print(flow[,c("step","rule","n_before","n_excluded","n_after","n_gold_included_excluded")], row.names=FALSE)

att <- data.frame(rule=names(RC), criterion=rlbl[names(RC)],
  attributed_n=as.integer(sapply(names(RC), function(r) sum(reason==r,na.rm=TRUE))),
  stringsAsFactors=FALSE)
att$pct_of_excluded <- round(100*att$attributed_n/sum(!avail),2)
save_csv(att, P("04_exclusion_attribution.csv"))
cat("\n---- 互斥归因 ----\n"); print(att, row.names=FALSE)

bd <- data.frame()
for (r in names(RC)) for (nm in names(rules[[r]])) {
  p <- TF(rules[[r]][[nm]])
  bd <- rbind(bd, data.frame(rule=r, condition=nm, n_flagged=sum(p),
    n_attributed=sum(reason==r & hit==nm, na.rm=TRUE), n_gold_included=sum(p&G),
    stringsAsFactors=FALSE))
}
save_csv(bd, P("04_condition_breakdown.csv"))

cm <- as.data.frame(table(recommended=ifelse(avail,"kept","excluded"),
                          gold=ifelse(G,"kept","excluded")))
save_csv(cm, P("04_gold_confusion.csv"))
cat("\n---- 与论文 9,841 的混淆矩阵 ----\n"); print(cm, row.names=FALSE)
log_msg("最终分析样本 %d | 保留论文纳入者 %d | 额外保留 %d | 排除论文纳入者 %d",
        sum(avail), sum(avail & G), sum(avail & !G), sum(!avail & G))

# --------------------------------------------------- 纳入 vs 排除 SMD ----
smd <- function(a,b) (mean(a,na.rm=TRUE)-mean(b,na.rm=TRUE))/
  sqrt((var(a,na.rm=TRUE)+var(b,na.rm=TRUE))/2)
sv <- c("age","cog_valid_items","cesd_valid_items","physical_activity",
        "unhealthy_lifestyle_score","cognition_score","cesd_score_prorated")
cmp <- data.frame()
for (v in sv) {
  a <- num(d[[v]])[avail]; b <- num(d[[v]])[!avail]
  cmp <- rbind(cmp, data.frame(variable=v,
    included=sprintf("%.2f (%.2f)",mean(a,na.rm=TRUE),sd(a,na.rm=TRUE)),
    excluded=sprintf("%.2f (%.2f)",mean(b,na.rm=TRUE),sd(b,na.rm=TRUE)),
    SMD=round(smd(a,b),3), p=sprintf("%.3g",suppressWarnings(t.test(a,b))$p.value),
    stringsAsFactors=FALSE))
}
for (v in c("gender","education_level","hukou","marital_status","L2_stroke","L2_memory_disease")) {
  x <- as.character(d[[v]]); tb <- table(factor(x,exclude=NULL), avail)
  p <- tryCatch(chisq.test(tb)$p.value, error=function(e) NA)
  cmp <- rbind(cmp, data.frame(variable=v,
    included=paste(sprintf("%s:%.1f%%",rownames(tb),100*tb[,2]/sum(tb[,2])),collapse="; "),
    excluded=paste(sprintf("%s:%.1f%%",rownames(tb),100*tb[,1]/sum(tb[,1])),collapse="; "),
    SMD=NA, p=sprintf("%.3g",p), stringsAsFactors=FALSE))
}
save_csv(cmp, P("04_SMD.csv"))
cat("\n---- 纳入 vs 排除 (SMD>0.1 提示选择偏倚) ----\n")
print(cmp[,c("variable","included","excluded","SMD","p")], row.names=FALSE)

# 三方样本对比
three <- data.frame(scheme=c("Paper gold (health_data.xlsx)","Recommended scheme (18, previous)",
                             "This cleaning v2 (wide-table start)"),
  n=c(9841,14412,sum(avail)),
  n_gold_included=c(9841,9611,sum(avail&G)),
  n_extra_kept=c(0,4801,sum(avail&!G)),
  note=c("论文实际口径，5,745 名排除者原因未披露",
         "分析变量集+有效性掩码+互斥归因，起点为 10 模块合并 19,395",
         "本轮：2020 宽表 20,180 为起点，DEM 19,395 为锚，B 类规则"),
  stringsAsFactors=FALSE)
save_csv(three, P("04_scheme_comparison.csv"))

saveRDS(d, P("cohort_final.rds"))
log_msg("保存 cohort_final.rds | STROBE/归因/SMD/ID 清单完成")
