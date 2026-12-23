# ==============================================================================
# 18_recommended_cleaning.R —— 推荐的数据清洗方案（"清洗大师"口径）
# ------------------------------------------------------------------------------
# 与 17 脚本的根本区别：不由"目标人数"倒推标准，而是
#   (1) 先定义分析变量集 (outcome / exposure / mediator / confounders)；
#   (2) 为每个变量建立"有效性掩码"，显式区分 结构性跳题/未测 与 真实缺失；
#   (3) 排除规则按临床与方法学理由排序，互斥归因、逐人可追溯；
#   (4) 报告 STROBE 流程、纳入 vs 排除标准化差异 (SMD)、缺失模式、敏感性网格。
# 输出前缀：rec_
# ==============================================================================
source("./R/10_setup_repro.R")
d <- readRDS(file.path(DIR_OUT,"cohort_with_flow.rds"))
N <- nrow(d); G <- d$in_gold
TF <- function(x) !is.na(x) & x
num <- function(x) suppressWarnings(as.numeric(as.character(x)))
log_msg("\n================ 18. 推荐清洗方案 ================")
log_msg("起点 N=%d | 论文金标准 %d", N, sum(G))

# ------------------------------------------------------------------------------
# STEP 0. 分析变量集（写进 Methods 的"必需变量"清单）
# ------------------------------------------------------------------------------
OUTCOME  <- "cognition_score"       # 认知 0-31
EXPOSURE <- "physical_activity"     # MET-min/week
MEDIATOR <- "unhealthy_lifestyle_score"
COV      <- c("age","gender","education_level","marital_status","hukou",
              "hypertension","diabetes","dyslipidemia")

# ------------------------------------------------------------------------------
# STEP 1. 有效性掩码：把"没测/跳题"显式编码为 NA，绝不把缺失当 0
# ------------------------------------------------------------------------------
cog_items <- c(paste0("dc00",1:5), paste0("dc007_",1:5,"_1"), "dc009",
               paste0("dc012_s",1:10), paste0("dc013_s",1:10))
Mvalid <- sapply(cog_items, function(v) !is.na(num(d[[v]])))
d$cog_valid_items <- rowSums(Mvalid)
# 认知得分：仅在有效题数达阈值时保留；否则 NA（17 脚本的 na.rm=TRUE 求和会把未测者记为 0）
d$cognition_score <- ifelse(d$cog_valid_items>=26, d$cognition_score_rebuilt, NA_real_)
# CES-D-10：>=8 题有效用均值*10（流行病学常用规则）；严格口径要求 10 题
cesd_items <- paste0("dc0",sprintf("%02d",16:25))
Mcesd <- sapply(cesd_items, function(v) num(d[[v]]))
d$cesd_score_prorated <- ifelse(d$cesd_valid_items>=8,
                                 rowMeans(Mcesd,na.rm=TRUE)*10, NA_real_)
d$cesd_score_strict   <- ifelse(d$cesd_valid_items==10, d$depression_score, NA_real_)
# 暴露 / 中介 / 协变量
d$pa_valid        <- !is.na(d$physical_activity) & !is.na(d$pa_naive)
d$lifestyle_valid <- !is.na(d$unhealthy_lifestyle_score)
d$cov_valid       <- Reduce(`&`, lapply(COV, function(v) !is.na(d[[v]])))
d$smoking_valid   <- !is.na(d$smoking_level)
d$drinking_valid  <- !is.na(d$drinking_l)
d$sleep_valid     <- !is.na(d$sleep)

# 缺失模式表（区分结构性跳题与真实缺失）
mp <- data.frame()
for (v in c("cog_valid_items<26","cesd_valid_items<8","cesd_valid_items<10",
            "!pa_valid","!lifestyle_valid","!sleep_valid","!cov_valid")) {
  p <- switch(v,
    "cog_valid_items<26"=d$cog_valid_items<26,
    "cesd_valid_items<8"=d$cesd_valid_items<8,
    "cesd_valid_items<10"=d$cesd_valid_items<10,
    "!pa_valid"=!d$pa_valid,"!lifestyle_valid"=!d$lifestyle_valid,
    "!sleep_valid"=!d$sleep_valid,"!cov_valid"=!d$cov_valid)
  mp <- rbind(mp,data.frame(pattern=v,n_flagged=sum(p),n_gold_included=sum(p&G),
    pct=round(100*sum(p)/N,2), interpretation=ifelse(sum(p)>N*0.1,
    "mostly structural skip / not administered","plausible item nonresponse"),
    stringsAsFactors=FALSE))
}
print(mp,row.names=FALSE); write.csv(mp,file.path(DIR_OUT,"rec_missing_pattern.csv"),row.names=FALSE)

# ------------------------------------------------------------------------------
# STEP 2. 排除规则（按临床/方法学理由排序，互斥归因）
#   R1 目标人群：CHARLS 45+；年龄用五波融合版补充（用户确认口径）
#   R2 器质性脑病：记忆相关疾病/中风直接影响认知结局，造成反向因果与测量混杂
#   R3 情感/精神问题：与 CES-D-10 及认知测验同源，避免共同方法偏倚
#   R4 核心协变量缺失（无法调整混杂）
#   R5 结局无效（认知测验有效题 <26，与论文纳入者最小有效题数一致）
#   R6 暴露/中介/抑郁无效（完整病例）
# ------------------------------------------------------------------------------
rules <- list(
  R1_age = list(
    "age<45"        = TF(d$age<45),
    "age missing"   = is.na(d$age)),
  R2_neuro = list(
    "da003_12_==1 (memory)" = TF(num(d$da003_12_)==1),
    "L2_memory_disease==1"  = TF(num(d$L2_memory_disease)==1),
    "da003_8_==1 (stroke)"  = TF(num(d$da003_8_)==1),
    "L2_stroke==1"          = TF(num(d$L2_stroke)==1)),
  R3_psych = list("da003_11_==1" = TF(num(d$da003_11_)==1)),
  R4_cov   = list("covariate missing" = !d$cov_valid),
  R5_outcome = list("cog_valid_items<26" = d$cog_valid_items<26),
  R6_complete = list(
    "PA invalid"          = !d$pa_valid,
    "lifestyle invalid"   = !d$lifestyle_valid,
    "CES-D <8 items"      = d$cesd_valid_items<8))
OR <- function(p) if(length(p)) Reduce(`|`,p) else rep(FALSE,N)
RC <- lapply(rules,OR)
rlbl <- c(R1_age="Target population: age >=45 (five-wave-fusion age) / age unavailable",
          R2_neuro="Organic brain disease: memory-related disease or stroke",
          R3_psych="Psychiatric / emotional problems (da003_11_)",
          R4_cov="Core confounders unavailable",
          R5_outcome="Outcome invalid: <26 valid cognition items",
          R6_complete="Complete case: exposure / mediator / CES-D invalid")

# 互斥归因 + 顺序流程
cat("\n---- [A] 推荐流程（互斥归因，顺序无关） ----\n")
avail <- rep(TRUE,N); reason <- rep(NA_character_,N); hit <- rep(NA_character_,N)
flow <- data.frame()
for (r in names(RC)) {
  sel <- which(avail & RC[[r]])
  nb <- sum(avail); reason[sel] <- r
  for (nm in names(rules[[r]])) {
    k <- sel[TF(rules[[r]][[nm]])[sel]]
    k <- k[is.na(hit[k])]; hit[k] <- nm
  }
  row <- data.frame(step=which(names(RC)==r), rule=r, criterion=rlbl[r],
    definition=paste(names(rules[[r]]),collapse=" | "), n_before=nb,
    n_excluded=length(sel), n_after=nb-length(sel),
    pct=round(100*length(sel)/nb,2), n_gold_included_excluded=sum(G[sel]),
    stringsAsFactors=FALSE)
  flow <- rbind(flow,row)
  log_msg("[REC %s] %-62s 排除 %5d / %5d -> %5d | 误伤论文纳入者 %d",
          r, rlbl[r], length(sel), nb, nb-length(sel), sum(G[sel]))
  dd <- d[sel,c("ID","age","age_source","gender","education_level","cog_valid_items",
                "cesd_valid_items","da003_11_","da003_12_","da003_8_",
                "L2_memory_disease","L2_stroke","physical_activity",
                "unhealthy_lifestyle_score","in_gold")]
  dd$rule <- rep(r,nrow(dd)); dd$hit_condition <- hit[sel]
  write.csv(dd,file.path(DIR_IDS,paste0("rec_excluded_",r,"_ids.csv")),row.names=FALSE)
  avail[sel] <- FALSE
}
d$rec_reason <- reason; d$rec_hit <- hit; d$rec_keep <- avail
log_msg("[REC] 最终分析样本 %d | 论文 9841 | 差 %+d",sum(avail),sum(avail)-sum(G))
cm <- table(recommended=ifelse(avail,"kept","excluded"),gold=ifelse(G,"kept","excluded"))
cat("混淆矩阵:\n"); print(cm)
write.csv(flow,file.path(DIR_OUT,"rec_exclusion_flow.csv"),row.names=FALSE)
write.csv(as.data.frame(cm),file.path(DIR_OUT,"rec_gold_comparison.csv"),row.names=FALSE)
att <- data.frame(rule=names(RC),criterion=rlbl[names(RC)],
  attributed_n=as.integer(sapply(names(RC),function(r) sum(reason==r,na.rm=TRUE))),
  stringsAsFactors=FALSE)
att$pct_of_excluded <- round(100*att$attributed_n/sum(!avail),2)
cat("\n---- [B] 排除原因互斥归因 ----\n"); print(att,row.names=FALSE)
write.csv(att,file.path(DIR_OUT,"rec_exclusion_attribution.csv"),row.names=FALSE)
breakdown <- data.frame()
for (r in names(RC)) for (nm in names(rules[[r]])) {
  p <- TF(rules[[r]][[nm]])
  breakdown <- rbind(breakdown,data.frame(rule=r,condition=nm,
    n_flagged=sum(p),n_attributed=sum(reason==r & hit==nm,na.rm=TRUE),
    n_gold_included=sum(p&G),stringsAsFactors=FALSE))
}
write.csv(breakdown,file.path(DIR_OUT,"rec_condition_breakdown.csv"),row.names=FALSE)

# ------------------------------------------------------------------------------
# STEP 3. 最终分析数据集
# ------------------------------------------------------------------------------
PV <- c("ID","household_ID","age","age_source","gender","education","education_level",
  "age_group","marital_status","hukou","rural","hypertension","diabetes","dyslipidemia",
  "smoking_level","drinking_l","night_sleep_hours","nap_hours","total_sleep_hours","sleep",
  "unhealthy_lifestyle_score","physical_activity","pa_naive","pa_ipaq","physical_activity_level",
  "depression_score","cesd_score_prorated","cesd_score_strict","cesd_valid_items",
  "cognition_score","cognition_score_rebuilt","cognition_score_csv31","cog_valid_items",
  "cognition21","weight","psu","in_gold","rec_reason","rec_hit")
PV <- intersect(PV,names(d))
fin <- d[avail,PV]
g <- H[match(fin$ID,H$ID),c("cognition_score","depression_score","physical_activity","unhealthy_lifestyle_score")]
names(g) <- paste0("gold_",names(g)); fin <- cbind(fin,g)
write.csv(fin,file.path(DIR_OUT,"rec_analytic_dataset.csv"),row.names=FALSE)
log_msg("保存: rec_analytic_dataset.csv (%d 行 x %d 列)",nrow(fin),ncol(fin))

# 模型用变量
A <- fin
A$male<-as.integer(A$gender=="Male"); A$married<-as.integer(A$marital_status=="Married")
A$agri<-as.integer(A$hukou=="Agricultural")
A$edu_med<-as.integer(A$education_level=="Medium"); A$edu_high<-as.integer(A$education_level=="High")
A$htn<-as.integer(A$hypertension=="Yes"); A$dm<-as.integer(A$diabetes=="Yes"); A$dys<-as.integer(A$dyslipidemia=="Yes")
CV<-c("age","male","married","agri","edu_med","edu_high","htn","dm","dys")
for (v in c("cognition_score","cognition_score_rebuilt","gold_cognition_score","physical_activity",
            "pa_ipaq","unhealthy_lifestyle_score","cesd_score_prorated","depression_score"))
  A[[paste0("z_",v)]] <- z(A[[v]])
fitm <- function(dat,y,x) {
  m <- lm(as.formula(paste(y,"~",paste(c(x,CV),collapse="+"))),data=dat)
  cf<-summary(m)$coefficients; ci<-suppressMessages(confint(m))
  data.frame(outcome=y,exposure=x,beta=cf[x,1],lo=ci[x,1],hi=ci[x,2],p=cf[x,4],n=nobs(m))
}
mm <- data.frame()
for (y in c("z_cognition_score","z_gold_cognition_score"))
  for (x in c("z_physical_activity","z_pa_ipaq","z_unhealthy_lifestyle_score"))
    mm <- rbind(mm,fitm(A,y,x))
cat("\n---- [C] 推荐样本上的主模型 ----\n"); print(mm,row.names=FALSE)
write.csv(mm,file.path(DIR_OUT,"rec_main_models.csv"),row.names=FALSE)

# ------------------------------------------------------------------------------
# STEP 4. 纳入 vs 排除：标准化差异 SMD（比 p 值更适合大样本）
# ------------------------------------------------------------------------------
smd <- function(a,b) (mean(a,na.rm=TRUE)-mean(b,na.rm=TRUE))/
  sqrt((var(a,na.rm=TRUE)+var(b,na.rm=TRUE))/2)
sv <- c("age","cog_valid_items","cesd_valid_items","physical_activity",
        "unhealthy_lifestyle_score","cognition_score","depression_score")
cmp <- data.frame()
for (v in sv) {
  a<-num(d[[v]])[avail]; b<-num(d[[v]])[!avail]
  cmp<-rbind(cmp,data.frame(variable=v,
    included=sprintf("%.2f (%.2f)",mean(a,na.rm=TRUE),sd(a,na.rm=TRUE)),
    excluded=sprintf("%.2f (%.2f)",mean(b,na.rm=TRUE),sd(b,na.rm=TRUE)),
    SMD=round(smd(a,b),3),p=sprintf("%.3g",suppressWarnings(t.test(a,b))$p.value),
    stringsAsFactors=FALSE))
}
for (v in c("gender","education_level","hukou","marital_status","L2_stroke","L2_memory_disease")) {
  x<-as.character(d[[v]]); tb<-table(factor(x,exclude=NULL),avail)
  p<-tryCatch(chisq.test(tb)$p.value,error=function(e) NA)
  cmp<-rbind(cmp,data.frame(variable=v,
    included=paste(sprintf("%s:%.1f%%",rownames(tb),100*tb[,2]/sum(tb[,2])),collapse="; "),
    excluded=paste(sprintf("%s:%.1f%%",rownames(tb),100*tb[,1]/sum(tb[,1])),collapse="; "),
    SMD=NA,p=sprintf("%.3g",p),stringsAsFactors=FALSE))
}
cat("\n---- [D] 纳入 vs 排除（SMD>0.1 提示选择偏倚）----\n"); print(cmp,row.names=FALSE)
write.csv(cmp,file.path(DIR_OUT,"rec_included_vs_excluded.csv"),row.names=FALSE)

# ------------------------------------------------------------------------------
# STEP 5. 敏感性网格：认知阈值 x CES-D 规则 x PA 口径 x 疾病排除
# ------------------------------------------------------------------------------
cat("\n---- [E] 敏感性网格 ----\n")
grid <- data.frame()
for (k in c(26,28,31)) for (cr in c("prorated","strict")) for (pa in c("cap","ipaq"))
  for (dis in c("with","without")) {
    base <- d$cov_valid & d$pa_valid & d$lifestyle_valid & (d$cog_valid_items>=k)
    base <- base & if(cr=="prorated") !is.na(d$cesd_score_prorated) else !is.na(d$cesd_score_strict)
    if(dis=="with") base <- base & !RC[[1]] & !RC[[2]] & !RC[[3]]
    S <- d[base,]
    if(nrow(S)<200) next
    S$male<-as.integer(S$gender=="Male"); S$married<-as.integer(S$marital_status=="Married")
    S$agri<-as.integer(S$hukou=="Agricultural")
    S$edu_med<-as.integer(S$education_level=="Medium"); S$edu_high<-as.integer(S$education_level=="High")
    S$htn<-as.integer(S$hypertension=="Yes"); S$dm<-as.integer(S$diabetes=="Yes"); S$dys<-as.integer(S$dyslipidemia=="Yes")
    S$Y<-z(ifelse(S$cog_valid_items>=k,S$cognition_score_rebuilt,NA))
    S$X<-z(if(pa=="cap") S$physical_activity else S$pa_ipaq)
    m<-lm(as.formula(paste("Y ~",paste(c("X",CV),collapse="+"))),data=S)
    cf<-summary(m)$coefficients; ci<-suppressMessages(confint(m))
    grid<-rbind(grid,data.frame(cog_threshold=k,cesd_rule=cr,pa_scale=pa,disease_exclusion=dis,
      n=nobs(m),beta=cf["X",1],lo=ci["X",1],hi=ci["X",2],p=cf["X",4],stringsAsFactors=FALSE))
  }
print(grid,row.names=FALSE)
write.csv(grid,file.path(DIR_OUT,"rec_sensitivity_grid.csv"),row.names=FALSE)
log_msg("敏感性: %d 组, beta 范围 [%.4f, %.4f], 全部 p<0.05: %s",
        nrow(grid),min(grid$beta),max(grid$beta),all(grid$p<0.05))

# ------------------------------------------------------------------------------
# STEP 6. 三方对比
# ------------------------------------------------------------------------------
u4 <- read.csv(file.path(DIR_OUT,"u4_analytic_dataset.csv"))
three <- data.frame(scheme=c("Paper gold (health_data.xlsx)","User 4 criteria (17)",
                             "Recommended (18)"), n=c(9841,nrow(u4),sum(avail)),
  n_gold_included=c(9841,sum(u4$in_gold),sum(G[avail])),
  n_extra_kept=c(0,sum(!u4$in_gold),sum(avail&!G)),stringsAsFactors=FALSE)
three$note <- c("论文实际口径，5,745 名排除者原因未披露",
  "只按 4 条疾病/年龄标准，未处理结局无效与缺失当 0",
  "分析变量集 + 有效性掩码 + 互斥归因 + 敏感性网格")
cat("\n---- [F] 三方方案对比 ----\n"); print(three,row.names=FALSE)
write.csv(three,file.path(DIR_OUT,"rec_three_way_comparison.csv"),row.names=FALSE)
saveRDS(d,file.path(DIR_OUT,"cohort_recommended.rds"))
log_msg("\n================ 18. 完成 ================")
