# ==============================================================================
# 17_user4_criteria.R —— 按用户指定的 4 条排除标准清洗样本（可复现 + 反推证据）
# ------------------------------------------------------------------------------
# 用户给定：精神疾病 583 / 记忆疾病 847 / 中风 1045 / 年龄<45 121
# 关键问题：论文/用户只给了"人数"，没给"哪道题、什么编码"。本脚本：
#   (1) 把 4 条文字标准翻译成语义最贴合、且 0 误伤论文纳入者的可执行编码；
#   (2) 顺序执行，输出逐步 n 与最终样本；
#   (3) 反推这 4 个目标数能否由任何明确编码精确产生；
#   (4) 做顺序敏感性分析（4 步全排列），证明"人数"随顺序变化、不可作为标准。
# 输出前缀：u4_
# ==============================================================================
source("./R/10_setup_repro.R")
d <- readRDS(file.path(DIR_OUT,"cohort_with_flow.rds"))
N <- nrow(d); G <- d$in_gold; E <- !G
TF <- function(x) !is.na(x) & x
num <- function(x) suppressWarnings(as.numeric(as.character(x)))

log_msg("\n================ 17. 用户 4 条标准清洗 ================")
log_msg("起点 N=%d | 金标准纳入 %d | 金标准排除 %d", N, sum(G), sum(E))

# ------------------------------------------------------------------------------
# 4 条标准的可执行定义（全部来自原始 .dta 题或五波融合长表派生标志）
#   da003_11_ : "情感及精神方面问题"       (Health Status and Functioning)
#   da003_12_ : "记忆相关疾病"             (与 L2_memory_disease 互为印证)
#   da003_8_  : "中风"                     (与 L2_stroke 互为印证)
#   age       : 五波融合版补充后的年龄（用户上一轮确认的口径）
# ------------------------------------------------------------------------------
cond <- list(
  spirit = list(
    "da003_11_==1" = TF(num(d$da003_11_)==1)),
  memory = list(
    "L2_memory_disease==1" = TF(num(d$L2_memory_disease)==1),
    "da003_12_==1"         = TF(num(d$da003_12_)==1)),
  stroke = list(
    "L2_stroke==1" = TF(num(d$L2_stroke)==1),
    "da003_8_==1"  = TF(num(d$da003_8_)==1)),
  age = list(
    "age<45 (L2_fusion)" = TF(d$age < 45)))
OR <- function(p) if (length(p)) Reduce(`|`, p) else rep(FALSE,N)
C <- lapply(cond, OR)
lbl <- c(spirit="Psychiatric / emotional problems (da003_11_)",
         memory="Memory-related disease (da003_12_ | L2_memory_disease)",
         stroke="Stroke (da003_8_ | L2_stroke)",
         age="Age < 45 (five-wave-fusion age)")
target <- c(spirit=583, memory=847, stroke=1045, age=121)

# ---- (1) 单个条件的安全性与命中数 ----
cat("\n---- 4 条标准的候选编码与命中数 ----\n")
u4_conds <- data.frame()
for (s in names(cond)) for (nm in names(cond[[s]])) {
  p <- cond[[s]][[nm]]
  u4_conds <- rbind(u4_conds, data.frame(step=s, source_var=nm,
    n_flagged=sum(p), n_gold_excluded=sum(p&E), n_gold_included=sum(p&G),
    safe=(sum(p&G)==0), stringsAsFactors=FALSE))
}
print(u4_conds, row.names=FALSE)
write.csv(u4_conds, file.path(DIR_OUT,"u4_criterion_coding.csv"), row.names=FALSE)

# ---- (2) 顺序执行（用户给定顺序） ----
cat("\n---- [A] 顺序执行（精神 -> 记忆 -> 中风 -> 年龄） ----\n")
flow <- data.frame(); rem <- rep(TRUE,N)
for (s in names(C)) {
  co <- C[[s]] & rem
  nb <- sum(rem); ne <- sum(co)
  row <- data.frame(step=which(names(C)==s), criterion=lbl[s], definition=paste(names(cond[[s]]),collapse=" | "),
    n_before=nb, n_excluded=ne, n_after=nb-ne, user_target_n=target[s],
    diff=ne-target[s], pct=round(100*ne/nb,2),
    n_gold_included_wrongly_excluded=sum(co&G), stringsAsFactors=FALSE)
  flow <- rbind(flow,row)
  log_msg("[U4 STEP %d] %-58s 排除 %5d / %5d -> %5d | 目标 %d 差 %+d | 误伤纳入者 %d",
          row$step, lbl[s], ne, nb, nb-ne, target[s], ne-target[s], sum(co&G))
  dd <- d[co, c("ID","age","age_source","gender","education_level","hukou",
                "da003_11_","da003_12_","da003_8_","L2_memory_disease","L2_stroke","in_gold")]
  dd$step <- row$step; dd$reason <- lbl[s]
  write.csv(dd, file.path(DIR_IDS, sprintf("u4_excluded_step%d_ids.csv", row$step)), row.names=FALSE)
  rem <- rem & !co
}
log_msg("[U4] 最终剩余 %d | 金标准 9841 | 多保留 %d 人", sum(rem), sum(rem)-sum(G))
cm <- table(rebuilt=ifelse(rem,"kept","excluded"), gold=ifelse(G,"kept","excluded"))
cat("混淆矩阵:\n"); print(cm)
write.csv(flow, file.path(DIR_OUT,"u4_exclusion_flow.csv"), row.names=FALSE)
write.csv(as.data.frame(cm), file.path(DIR_OUT,"u4_gold_comparison.csv"), row.names=FALSE)

# ---- (3) 目标人数反推：任何单一条件 / 两条件并集能否精确命中 ----
cat("\n---- [B] 目标人数能否由明确编码精确产生 ----\n")
allc <- list()
for (s in names(cond)) for (nm in names(cond[[s]])) allc[[paste0(s,":",nm)]] <- cond[[s]][[nm]]
raw <- grep("^da003_", names(d), value=TRUE)
for (v in raw) allc[[paste0("dta:",v,"==1")]] <- TF(num(d[[v]])==1)
for (v in grep("^L2_",names(d),value=TRUE)) allc[[paste0("L2:",v,"==1")]] <- TF(num(d[[v]])==1)
allc[["dta:age<45"]] <- TF(d$age<45)
allc[["dta:age<45_wide"]] <- TF(num(d$age_wide)<45)
nmc <- names(allc)
matching <- data.frame()
for (t in unique(target)) {
  one <- nmc[sapply(nmc, function(k) sum(allc[[k]])==t)]
  safeone <- one[vapply(one, function(k) sum(allc[[k]]&G)==0, logical(1))]
  two <- character()
  for (i in seq_along(nmc)) for (j in i:length(nmc)) {
    if (i==j) next
    p <- allc[[nmc[i]]] | allc[[nmc[j]]]
    if (sum(p)==t && sum(p&G)==0) two <- c(two, paste(nmc[i],"|",nmc[j]))
  }
  matching <- rbind(matching, data.frame(target_n=t,
    exact_single_cond=paste(one,collapse=" ; "),
    exact_single_safe=paste(safeone,collapse=" ; "),
    exact_2cond_safe_union=paste(head(two,5),collapse=" ; "),
    n_exact_2cond_safe=length(two), stringsAsFactors=FALSE))
}
print(matching, row.names=FALSE)
write.csv(matching, file.path(DIR_OUT,"u4_target_matching.csv"), row.names=FALSE)

# ---- (4) 顺序敏感性：4 步全排列（24 种）下每步人数变化范围 ----
cat("\n---- [C] 顺序敏感性（4 步所有排列） ----\n")
perm4 <- function(v) {
  if (length(v)==1) return(matrix(v,nrow=1))
  do.call(rbind, lapply(seq_along(v), function(i) cbind(v[i], perm4(v[-i]))))
}
perms <- perm4(names(C))
sens <- data.frame()
for (r in seq_len(nrow(perms))) {
  rr <- rep(TRUE,N); ord <- perms[r,]
  for (s in ord) { co <- C[[s]] & rr; sens <- rbind(sens, data.frame(
    perm=paste(ord,collapse=">"), step=s, n_excluded=sum(co), stringsAsFactors=FALSE)); rr <- rr & !co }
}
agg <- aggregate(n_excluded~step, sens, function(x) c(min=min(x),max=max(x),mean=mean(x)))
agg <- data.frame(step=agg$step, min=agg$n_excluded[,"min"], max=agg$n_excluded[,"max"],
                  mean=round(agg$n_excluded[,"mean"],1), target=target[agg$step],
                  stringsAsFactors=FALSE)
print(agg, row.names=FALSE)
write.csv(sens, file.path(DIR_OUT,"u4_order_sensitivity.csv"), row.names=FALSE)
write.csv(agg,  file.path(DIR_OUT,"u4_order_sensitivity_summary.csv"), row.names=FALSE)

# ---- (5) 互斥归因（在 9554 名金标准排除者内部） ----
cat("\n---- [D] 互斥归因（仅在金标准排除者中） ----\n")
avail <- E; attr <- rep(NA_character_,N)
for (s in names(C)) { sel <- which(avail & C[[s]]); attr[sel] <- s; avail[sel] <- FALSE }
at <- data.frame(step=names(C), criterion=lbl[names(C)],
  attributed_n=as.integer(sapply(names(C),function(s) sum(attr==s,na.rm=TRUE))),
  user_target_n=as.integer(target[names(C)]), stringsAsFactors=FALSE)
at$diff <- at$attributed_n-at$user_target_n
at$unattributed <- 0; at$unattributed[nrow(at)] <- sum(avail)
print(at,row.names=FALSE)
write.csv(at, file.path(DIR_OUT,"u4_exclusion_attribution.csv"), row.names=FALSE)
A <- data.frame(ID=d$ID[E], reason=attr[E], age=d$age[E], gender=d$gender[E],
  da003_11_=d$da003_11_[E], da003_12_=d$da003_12_[E], da003_8_=d$da003_8_[E],
  L2_memory_disease=d$L2_memory_disease[E], L2_stroke=d$L2_stroke[E],
  stringsAsFactors=FALSE)
write.csv(A, file.path(DIR_IDS,"u4_attributed_exclusions.csv"), row.names=FALSE)

# ---- (6) 用户方案最终分析数据集 ----
PV <- c("ID","household_ID","age","age_source","gender","education","education_level",
  "age_group","marital_status","hukou","rural","hypertension","diabetes","dyslipidemia",
  "smoking_level","drinking_l","night_sleep_hours","nap_hours","total_sleep_hours","sleep",
  "unhealthy_lifestyle_score","physical_activity","pa_naive","pa_ipaq","physical_activity_level",
  "depression_score","cesd_valid_items","cognition_score_rebuilt","cognition_score_csv31",
  "cognition21","L2_stroke","L2_memory_disease","weight","psu","in_gold")
PV <- intersect(PV,names(d))
fin <- d[rem,PV]
g <- H[match(fin$ID,H$ID),c("cognition_score","depression_score","physical_activity","unhealthy_lifestyle_score")]
names(g) <- paste0("gold_",names(g))
fin <- cbind(fin,g)
write.csv(fin, file.path(DIR_OUT,"u4_analytic_dataset.csv"), row.names=FALSE)
log_msg("保存: u4_analytic_dataset.csv (%d 行 x %d 列)", nrow(fin), ncol(fin))
# 用户方案上的主模型（认知 z ~ PA z + 协变量），用于说明样本放宽后结论是否变
A2 <- fin; A2$male<-as.integer(A2$gender=="Male"); A2$married<-as.integer(A2$marital_status=="Married")
A2$agri<-as.integer(A2$hukou=="Agricultural"); A2$edu_med<-as.integer(A2$education_level=="Medium")
A2$edu_high<-as.integer(A2$education_level=="High")
A2$htn<-as.integer(A2$hypertension=="Yes"); A2$dm<-as.integer(A2$diabetes=="Yes"); A2$dys<-as.integer(A2$dyslipidemia=="Yes")
COV<-c("age","male","married","agri","edu_med","edu_high","htn","dm","dys")
# 用"重建变量"在放宽后的 17034 人完整样本上评估（不依赖只在 9841 人中存在的 gold 值）
A2$COG_z<-z(A2$cognition_score_rebuilt); A2$PA_z<-z(A2$physical_activity)
A2$UL_z<-z(A2$unhealthy_lifestyle_score); A2$PAipaq_z<-z(A2$pa_ipaq)
A2$COG_gold_z<-z(A2$gold_cognition_score)
mm<-data.frame()
for(out in c("COG_z","COG_gold_z")) for(x in c("PA_z","UL_z","PAipaq_z")){
  m<-lm(as.formula(paste(out,"~",paste(c(x,COV),collapse="+"))),data=A2)
  cf<-summary(m)$coefficients; ci<-suppressMessages(confint(m))
  mm<-rbind(mm,data.frame(outcome=out,model=x,beta=cf[x,1],lo=ci[x,1],hi=ci[x,2],p=cf[x,4],n=nobs(m)))}
cat("\n---- 用户方案上的主模型复核（重建变量=全 17034 人 / gold 认知=9841 人）----\n"); print(mm,row.names=FALSE)
write.csv(mm, file.path(DIR_OUT,"u4_main_models.csv"), row.names=FALSE)
log_msg("\n================ 17. 完成 ================")
