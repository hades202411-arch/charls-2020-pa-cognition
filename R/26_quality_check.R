# ==============================================================================
# 26_quality_check.R —— S8 清洗后质量校验：断言 / 主模型复核 / 敏感性 / HTML 报告
# ==============================================================================
source("./R/20_init_contract.R")
log_msg("\n================ S8 清洗后质量校验 ================")
fin <- readRDS(P("clean_analytic_dataset.rds"))
full <- readRDS(P("cohort_final.rds"))
flow <- read.csv(P("04_STROBE_flow.csv"), check.names=FALSE)
H <- read.xlsx(P_GOLD); H$ID <- as.character(H$ID)
N <- nrow(fin); G <- fin$in_gold == 1
CORE <- c("cognition_score","physical_activity","cesd_score_prorated","unhealthy_lifestyle_score")
COV  <- c("age","gender","education_level","marital_status","hukou","hypertension","diabetes","dyslipidemia")

chk <- function(id, assertion, result, detail)
  data.frame(id=id, assertion=assertion, result=ifelse(result,"PASS","FAIL"),
             detail=detail, stringsAsFactors=FALSE)
QC <- rbind(
 chk("Q1","最终样本主键唯一且无重复行",
     length(unique(fin$ID))==N && sum(duplicated(fin))==0,
     sprintf("N=%d, unique ID=%d, duplicated rows=%d",N,length(unique(fin$ID)),sum(duplicated(fin)))),
 chk("Q2","4 核心 + 8 协变量在最终样本内无 NA（complete-case）",
     all(sapply(c(CORE,COV), function(v) sum(is.na(fin[[v]]))==0)),
     paste(sprintf("%s:%d",c(CORE,COV),sapply(c(CORE,COV),function(v) sum(is.na(fin[[v]])))),collapse="; ")),
 chk("Q3","取值域硬约束全部满足",
     { cs <- read.csv(P("03_range_constraints.csv"),check.names=FALSE); all(cs$status=="PASS") },
     paste0("硬约束项 ",nrow(read.csv(P("03_range_constraints.csv"),check.names=FALSE))," 项")),
 chk("Q4","命名与类型契约匹配",
     { nc <- read.csv(P("02_naming_check.csv"),check.names=FALSE)
       sum(nc$exists)==nrow(nc) && sum(nc$duplicate)==0 },
     "40 个分析变量全部生成，无重名；2 个官方键名 ID/household_ID 保留大写以便追溯"),
 chk("Q5","纳排流程算术闭合",
     19395 - sum(flow$n_excluded) == N,
     sprintf("19,395 - %d = %d",sum(flow$n_excluded),N)),
 chk("Q6","逐步排除理由互斥归因完整",
     { a <- read.csv(P("04_exclusion_attribution.csv"),check.names=FALSE)
       sum(a$attributed_n)==19395-N },
     sprintf("归因合计 %d = 排除 %d",sum(a$attributed_n),19395-N)),
 chk("Q7","逐步 ID 清单齐备",
     length(list.files(DIR_IDS,pattern="^excluded_R.*\\.csv$"))==6,
     paste(length(list.files(DIR_IDS,pattern="^excluded_R.*\\.csv$")),"份")),
 chk("Q8","纳入 vs 排除 SMD 表已产出",
     file.exists(P("04_SMD.csv")), "04_SMD.csv"),
 chk("Q9","原始快照与一键重算脚本存在",
     file.exists(P("cohort_wide_raw.rds")) && file.exists("./R/run_cleaning_v2.R"),
     "cohort_wide_raw.rds + run_cleaning_v2.R"))
save_csv(QC, P("06_quality_check.csv"))
cat("\n---- 质量校验断言 ----\n"); print(QC[,c("id","result","detail")], row.names=FALSE)

# -------------------------------------------------- 描述统计 vs 论文锚点 ----
desc <- data.frame()
for (v in c("age","cesd_score_prorated","cognition_score","physical_activity","unhealthy_lifestyle_score")) {
  x <- num(fin[[v]]); xg <- num(H[[ifelse(v=="cesd_score_prorated","depression_score",v)]])
  desc <- rbind(desc, data.frame(variable=v,
    cleaned=sprintf("%.2f (%.2f)",mean(x,na.rm=TRUE),sd(x,na.rm=TRUE)),
    paper_9841=sprintf("%.2f (%.2f)",mean(xg,na.rm=TRUE),sd(xg,na.rm=TRUE)),
    stringsAsFactors=FALSE))
}
for (v in c("physical_activity_level","education_level","gender")) {
  a <- 100*table(factor(as.character(fin[[v]]),exclude=NULL))/N
  desc <- rbind(desc, data.frame(variable=v,
    cleaned=paste(sprintf("%s:%.1f%%",names(a),a),collapse="; "),
    paper_9841="见 Table 1", stringsAsFactors=FALSE))
}
for (v in c("hypertension","diabetes","dyslipidemia"))
  desc <- rbind(desc, data.frame(variable=v,
    cleaned=sprintf("%.1f%% Yes",100*mean(as.character(fin[[v]])=="Yes")),
    paper_9841=c("hypertension"="33.7%","diabetes"="12.0%","dyslipidemia"="23.3%")[v],
    stringsAsFactors=FALSE))
desc <- rbind(desc, data.frame(variable="ceiling_flag",
  cleaned=sprintf("%d (%.1f%%)",sum(fin$ceiling_flag==1),100*mean(fin$ceiling_flag==1)),
  paper_9841="563 (5.7%)", stringsAsFactors=FALSE))
save_csv(desc, P("06_descriptive_vs_paper.csv"))
cat("\n---- 描述统计 vs 论文锚点（样本不同，仅作口径对照）----\n"); print(desc, row.names=FALSE)

# ------------------------------------------------------------ 主模型复核 ----
A <- fin
A$male <- as.integer(A$gender=="Male"); A$married <- as.integer(A$marital_status=="Married")
A$agri <- as.integer(A$hukou=="Agricultural")
A$edu_med <- as.integer(A$education_level=="Medium"); A$edu_high <- as.integer(A$education_level=="High")
A$htn <- as.integer(A$hypertension=="Yes"); A$dm <- as.integer(A$diabetes=="Yes")
A$dys <- as.integer(A$dyslipidemia=="Yes")
CV <- c("age","male","married","agri","edu_med","edu_high","htn","dm","dys")
fitm <- function(dat, y, x) {
  m <- lm(as.formula(paste(y,"~",paste(c(x,CV),collapse="+"))), data=dat)
  cf <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  data.frame(outcome=y, exposure=x, beta=round(cf[x,1],4), lo=round(ci[x,1],4),
             hi=round(ci[x,2],4), p=signif(cf[x,4],3), n=nobs(m), stringsAsFactors=FALSE)
}
mm <- rbind(
 fitm(A,"z_cognition_score","z_physical_activity"),
 fitm(A,"z_cognition_score","z_unhealthy_lifestyle_score"),
 fitm(A[A$ceiling_flag==0,],"z_cognition_score","z_physical_activity"))
mm$scenario <- c("主模型 (cap 口径)","主模型 (生活方式)","敏感性: 排除 ceiling reporters")
save_csv(mm, P("06_main_models.csv"))
cat("\n---- 主模型复核 ----\n"); print(mm, row.names=FALSE)

# Cronbach alpha (CES-D-10, 最终样本)
cesd <- paste0("dc0",16:25)
M <- sapply(cesd, function(v) { x <- num(full[[v]])[full$keep]; ifelse(x %in% 1:4,x-1,NA_real_) })
M[,c("dc020","dc023")] <- 3-M[,c("dc020","dc023")]
k <- ncol(M); vv <- sum(apply(M,2,var,na.rm=TRUE)); vt <- var(rowSums(M),na.rm=TRUE)
alpha <- k/(k-1)*(1-vv/vt)
log_msg("CES-D-10 Cronbach alpha = %.3f (论文 0.804)", alpha)

# ------------------------------------------------------------ 敏感性网格 ----
grid <- data.frame()
for (k in c(26,28,31)) for (cr in c("prorated","strict")) for (pa in c("cap","ipaq"))
  for (dis in c("with","without")) {
    base <- full$cov_valid==1 & full$pa_valid==1 & full$lifestyle_valid==1 &
            full$cog_valid_items>=k
    base <- base & if(cr=="prorated") !is.na(full$cesd_score_prorated) else !is.na(full$cesd_score_strict)
    if (dis=="with") base <- base & !(full$age<45) &
      !(TF(num(full$da003_12_)==1) | TF(num(full$L2_memory_disease)==1) |
        TF(num(full$da003_8_)==1)  | TF(num(full$L2_stroke)==1)) &
      !TF(num(full$da003_11_)==1)
    S <- full[base,]
    if (nrow(S)<200) next
    S$male<-as.integer(S$gender=="Male"); S$married<-as.integer(S$marital_status=="Married")
    S$agri<-as.integer(S$hukou=="Agricultural")
    S$edu_med<-as.integer(S$education_level=="Medium"); S$edu_high<-as.integer(S$education_level=="High")
    S$htn<-as.integer(S$hypertension=="Yes"); S$dm<-as.integer(S$diabetes=="Yes")
    S$dys<-as.integer(S$dyslipidemia=="Yes")
    S$Y <- z(ifelse(S$cog_valid_items>=k,S$cognition_score_rebuilt,NA))
    S$X <- z(if(pa=="cap") S$physical_activity else S$pa_ipaq)
    m <- lm(as.formula(paste("Y ~",paste(c("X",CV),collapse="+"))), data=S)
    cf <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
    grid <- rbind(grid, data.frame(cog_threshold=k, cesd_rule=cr, pa_scale=pa,
      disease_exclusion=dis, n=nobs(m), beta=round(cf["X",1],4),
      lo=round(ci["X",1],4), hi=round(ci["X",2],4), p=signif(cf["X",4],3),
      stringsAsFactors=FALSE))
  }
save_csv(grid, P("06_sensitivity_grid.csv"))
log_msg("敏感性网格 %d 组: beta [%.4f, %.4f], 全部 p<0.05 = %s",
        nrow(grid), min(grid$beta), max(grid$beta), all(grid$p<0.05))

# ------------------------------------------------------------- 审计包清单 ----
idx <- data.frame(file=list.files(DIR_C2, pattern="\\.(csv|rds|dta|html)$"),
                  stringsAsFactors=FALSE)
idx$size_kb <- round(file.info(file.path(DIR_C2,idx$file))$size/1024,1)
idx$section <- substr(idx$file,1,2)
save_csv(idx, P("06_audit_index.csv"))

# ------------------------------------------------------------- HTML 报告 ----
h <- function(x) paste(x,collapse="\n")
rows <- function(df, cols) paste("<tr>", paste(sprintf("<td>%s</td>", df[[cols[1]]]),
  sprintf("<td>%s</td>", df[[cols[2]]]), sprintf("<td>%s</td>", df[[cols[3]]]),
  sprintf("<td>%s</td>", if(length(cols)>3) df[[cols[4]]] else ""), "</tr>", sep=""), collapse="")
css <- "body{font-family:-apple-system,'Segoe UI','Microsoft YaHei',sans-serif;line-height:1.7;color:#1f2937;max-width:1000px;margin:0 auto;padding:28px}h1{font-size:23px;border-bottom:2px solid #2563eb;padding-bottom:8px}h2{font-size:18px;margin-top:30px;border-left:4px solid #2563eb;padding-left:9px}table{border-collapse:collapse;width:100%;font-size:13px;margin:10px 0}th,td{border:1px solid #d1d5db;padding:6px 9px;text-align:left}th{background:#eff6ff}.pass{color:#15803d;font-weight:600}.fail{color:#b91c1c;font-weight:600}.note{background:#f8fafc;border:1px solid #e2e8f0;border-radius:8px;padding:10px 14px;margin:12px 0}.bar{background:#dbeafe;height:14px;display:inline-block;vertical-align:middle}"
qrows <- paste(sprintf("<tr><td>%s</td><td>%s</td><td class='%s'>%s</td><td>%s</td></tr>",
  QC$id, QC$assertion, ifelse(QC$result=="PASS","pass","fail"), QC$result, QC$detail), collapse="")
frows <- paste(sprintf("<tr><td>%d</td><td>%s</td><td>%s</td><td>%d</td><td>%d</td><td>%d</td><td>%d</td></tr>",
  flow$step, flow$rule, flow$criterion, flow$n_before, flow$n_excluded, flow$n_after,
  flow$n_gold_included_excluded), collapse="")
drows <- paste(sprintf("<tr><td>%s</td><td>%s</td><td>%s</td></tr>",
  desc$variable, desc$cleaned, desc$paper_9841), collapse="")
mrows <- paste(sprintf("<tr><td>%s</td><td>%s</td><td>%s</td><td>[%s, %s]</td><td>%s</td><td>%d</td></tr>",
  mm$scenario, mm$outcome, mm$beta, mm$lo, mm$hi, mm$p, mm$n), collapse="")
brows <- paste(sprintf("<tr><td>B%s</td><td>%s</td><td>%s</td></tr>",
  1:7, read.csv(P("00_rules_B_contract.csv"),check.names=FALSE)$rule,
  read.csv(P("00_rules_B_contract.csv"),check.names=FALSE)$adopted), collapse="")
html <- c("<!DOCTYPE html><html lang='zh-CN'><head><meta charset='UTF-8'><title>清洗后质量校验报告</title><style>",css,"</style></head><body>",
 "<h1>清洗后数据质量校验报告</h1>",
 sprintf("<p>起点 <b>CHARLS2020_Merged_Wide.dta</b> (20,180 × 4,213) ｜ 锚 <b>Demographic_Background.dta</b> 19,395 ｜ 初始化格式 UTF-8 CSV ｜ 终点 <b>N = %d</b></p>",N),
 "<div class='note'>本轮按 B 类规则执行，未预设目标人数；样本由 R1–R6 互斥归因决定。论文 9,841 人仅作为金标准对照，不等同于本轮清洗口径。</div>",
 "<h2>一、B 类规则采用值</h2><table><tr><th>编号</th><th>规则</th><th>采用值</th></tr>",brows,"</table>",
 "<h2>二、STROBE 纳排流程</h2><table><tr><th>步</th><th>规则</th><th>判定依据</th><th>前</th><th>排除</th><th>后</th><th>误伤论文纳入者</th></tr>",frows,"</table>",
 "<h2>三、质量校验断言</h2><table><tr><th>ID</th><th>断言</th><th>结果</th><th>明细</th></tr>",qrows,"</table>",
 "<h2>四、描述统计与论文锚点对照</h2><table><tr><th>变量</th><th>本轮清洗后</th><th>论文 9,841</th></tr>",drows,"</table>",
 sprintf("<p>CES-D-10 Cronbach α = %.3f（论文 0.804）</p>",alpha),
 "<h2>五、主模型复核</h2><table><tr><th>场景</th><th>结局</th><th>β</th><th>95% CI</th><th>p</th><th>n</th></tr>",mrows,"</table>",
 sprintf("<h2>六、敏感性网格</h2><p>%d 组（认知阈值 26/28/31 × CES-D 规则 × PA 口径 × 疾病排除），β 范围 [%.4f, %.4f]，全部 p&lt;0.05 = %s。详见 06_sensitivity_grid.csv。</p>",
   nrow(grid), min(grid$beta), max(grid$beta), all(grid$p<0.05)),
 "<h2>七、待确认假设（不隐藏在代码中）</h2><div class='note'>A4 六步纳排的可执行编码以 R1–R6 语义规则代替（论文只给人数）；A5 认知分数采用标准 31 分制重建（即时 DC012 + 延迟 DC028 + 心智状况），论文 cognition_score 的 0.5 步长自定义口径仅作金标准对照；A7 最终 N 由规则决定并显式对照 9,841 / 14,412。三条红线：不按人数反推条件、不静默换样本、不把未施测当 0 分。</div>",
 "<h2>八、审计包</h2>",sprintf("<p>共 %d 个文件（CSV / RDS / DTA / HTML），逐步排除 ID 清单 %d 份，清单见 06_audit_index.csv。</p>",
   nrow(idx), length(list.files(DIR_IDS,pattern="\\.csv$"))),
 "<p style='margin-top:30px;color:#6b7280;font-size:12px;border-top:1px solid #e5e7eb;padding-top:10px'>生成于 2026-12-20 · RStudio 清洗流水线 v2</p></body></html>")
writeLines(html, P("06_quality_report.html"), useBytes=TRUE)
log_msg("写出 06_quality_report.html | 质量校验 %s", ifelse(all(QC$result=="PASS"),"全部 PASS","存在 FAIL"))
