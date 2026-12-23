# ==============================================================================
# 36_quality_report.R —— 清洗后质量校验（断言 + 描述统计 + 信度）
# ==============================================================================
source("./R/30_setup_fresh.R")
log_msg("\n================ 36. 质量校验 ================")
fin <- readRDS(P3("clean_dataset.rds"))
d   <- readRDS(P3("cohort_final.rds"))
N <- nrow(fin)

# ------------------------------------------------------------ 断言 ---- ----
QA <- data.frame(check = character(), expected = character(), observed = character(),
                 pass = logical(), stringsAsFactors = FALSE)
add_qa <- function(check, expected, observed, pass) {
  QA <<- rbind(QA, data.frame(check = check, expected = expected,
                              observed = as.character(observed), pass = pass, stringsAsFactors = FALSE))
}

flow <- read.csv(P3("04_exclusion_flow.csv"))
add_qa("纳排闭合：起点 - 逐步排除 = 最终样本", "19395 - 4968 = 14427",
       sprintf("%d - %d = %d", 19395, sum(flow$n_excluded), N),
       (19395 - sum(flow$n_excluded)) == N)
add_qa("主键唯一且非缺失", "0 重复 / 0 缺失",
       sprintf("%d 重复 / %d 缺失", sum(duplicated(fin$ID)), sum(is.na(fin$ID))),
       sum(duplicated(fin$ID)) == 0 && sum(is.na(fin$ID)) == 0)

AV <- c("age","gender","education_level","marital_status","hukou","rural",
        "hypertension","diabetes","dyslipidemia","cognition_score","physical_activity",
        "depression_score","unhealthy_lifestyle_score")
nmiss <- sum(sapply(AV, function(v) sum(is.na(fin[[v]]))))
add_qa("13 个核心分析变量零缺失", "0", nmiss, nmiss == 0)

add_qa("认知总分范围 0-31", "全部在 [0,31]",
       sprintf("[%g,%g]", min(fin$cognition_score), max(fin$cognition_score)),
       all(fin$cognition_score >= 0 & fin$cognition_score <= 31))
add_qa("抑郁总分范围 0-30", "全部在 [0,30]",
       sprintf("[%g,%g]", min(fin$depression_score), max(fin$depression_score)),
       all(fin$depression_score >= 0 & fin$depression_score <= 30))
add_qa("体力活动 >= 0", "无负值", sprintf("[%g,%g]", min(fin$physical_activity), max(fin$physical_activity)),
       all(fin$physical_activity >= 0))
add_qa("生活方式评分 0-3", "全部在 [0,3]",
       sprintf("[%g,%g]", min(fin$unhealthy_lifestyle_score), max(fin$unhealthy_lifestyle_score)),
       all(fin$unhealthy_lifestyle_score >= 0 & fin$unhealthy_lifestyle_score <= 3))
add_qa("PA = 三域之和", "max|diff| < 1e-6",
       sprintf("%.2e", max(abs(fin$physical_activity -
                              (fin$pa_met_vigorous + fin$pa_met_moderate + fin$pa_met_walking)))),
       max(abs(fin$physical_activity - (fin$pa_met_vigorous + fin$pa_met_moderate + fin$pa_met_walking))) < 1e-6)
lsum <- as.integer(fin$smoking_status == "Current") +
        as.integer(fin$drinking_status == ">=1/month") +
        as.integer(fin$total_sleep_hours < 6 | fin$total_sleep_hours > 8)
add_qa("生活方式 = 三分量之和", "完全一致",
       sprintf("max|diff|=%g", max(abs(fin$unhealthy_lifestyle_score - lsum))),
       isTRUE(all(fin$unhealthy_lifestyle_score == lsum)))
add_qa("认知分量范围", "orient 0-5, serial 0-5, draw 0-1, imm 0-10, del 0-10",
       sprintf("%g-%g / %g-%g / %g-%g / %g-%g / %g-%g",
               min(fin$cog_orientation), max(fin$cog_orientation),
               min(fin$cog_serial7), max(fin$cog_serial7),
               min(fin$cog_drawing), max(fin$cog_drawing),
               min(fin$cog_immediate), max(fin$cog_immediate),
               min(fin$cog_delayed), max(fin$cog_delayed)),
       all(fin$cog_orientation <= 5) && all(fin$cog_serial7 <= 5) &&
         all(fin$cog_drawing <= 1) && all(fin$cog_immediate <= 10) && all(fin$cog_delayed <= 10))

# 分类变量水平完整
lv <- list(gender = c("Male","Female"),
           education_level = c("Primary or below","Junior high","Senior high/vocational","College or above"),
           hukou = c("Agricultural","Non-agricultural","Unified","None"),
           marital_status = c("Married/partnered","Other"),
           physical_activity_level = c("Low","Moderate","High"))
lp <- TRUE; ltxt <- ""
for (v in names(lv)) {
  ok <- identical(levels(fin[[v]]), lv[[v]]) && all(!is.na(fin[[v]]))
  lp <- lp && ok
  ltxt <- paste0(ltxt, sprintf("%s:%d ", v, nlevels(fin[[v]])))
}
add_qa("分类变量水平与顺序完整", paste(names(lv), collapse = ","), trimws(ltxt), lp)

# z 分数均值 0 SD 1
zc <- c("z_cognition_score","z_physical_activity","z_depression_score","z_unhealthy_lifestyle_score")
zmax <- max(abs(sapply(zc, function(v) mean(fin[[v]]))), abs(sapply(zc, function(v) sd(fin[[v]])) - 1))
add_qa("z 分数均值 0 / SD 1", "max|dev| < 1e-6", sprintf("%.2e", zmax), zmax < 1e-6)

# 信度：CES-D-10 Cronbach alpha（最终样本，原始 10 题）
CDat <- sapply(paste0("dc0", 16:25), function(v) num(d[[v]])[d$keep])
CDat[CDat < 1 | CDat > 4] <- NA
alpha_fun <- function(M) {
  M <- M[complete.cases(M), , drop = FALSE]
  k <- ncol(M); v <- apply(M, 2, var)
  k / (k - 1) * (1 - sum(v) / var(rowSums(M)))
}
a <- alpha_fun(CDat)
add_qa("CES-D-10 内部一致性 Cronbach alpha >= 0.70", ">=0.70", sprintf("%.3f (n=%d)", a, sum(complete.cases(CDat))), a >= 0.70)
save_csv(QA, P3("06_quality_assertions.csv"))
print(QA[, c("check","observed","pass")], row.names = FALSE)

# ---------------------------------------------------------- 描述统计 ----
cont <- c("age","cognition_score","physical_activity","depression_score",
          "unhealthy_lifestyle_score","total_sleep_hours","night_sleep_hours")
desc <- data.frame()
for (v in cont) {
  x <- num(fin[[v]])
  desc <- rbind(desc, data.frame(variable = v, level = "continuous",
                                 value = sprintf("%.2f (%.2f)", mean(x), sd(x)),
                                 n = sum(!is.na(x)), stringsAsFactors = FALSE))
}
for (v in c("gender","education_level","marital_status","hukou","rural",
            "hypertension","diabetes","dyslipidemia","physical_activity_level",
            "depression_level","sleep_duration_cat","smoking_status","drinking_status")) {
  tb <- table(fin[[v]])
  desc <- rbind(desc, data.frame(variable = v, level = names(tb),
                                 value = sprintf("%d (%.1f%%)", as.integer(tb), 100 * as.integer(tb) / N),
                                 n = as.integer(tb), stringsAsFactors = FALSE))
}
save_csv(desc, P3("06_descriptives.csv"))
print(desc[desc$variable %in% c("age","cognition_score","physical_activity","depression_score",
                                "unhealthy_lifestyle_score"), ], row.names = FALSE)

# 信度表
rel <- data.frame(scale = "CES-D-10", n_items = 10, cronbach_alpha = round(a, 3),
                  n_complete = sum(complete.cases(CDat)), stringsAsFactors = FALSE)
save_csv(rel, P3("06_reliability.csv"))

# 结构摘要（供 HTML 报告使用）
struct <- data.frame(item = c("raw_rows","anchor_rows","final_rows","excluded_rows","final_pct"),
                     value = c(20180, 19395, N, 19395 - N, round(100 * N / 19395, 1)))
save_csv(struct, P3("06_structure_summary.csv"))

log_msg("质量校验: %d/%d PASS", sum(QA$pass), nrow(QA))
log_msg("CES-D-10 alpha = %.3f", a)
