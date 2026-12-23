# ==============================================================================
# 50_v4_analysis.R —— v4 主样本统计分析与敏感性
# 与原稿一致：PA / 不健康生活方式 / 抑郁 / 认知 z 标准化；协变量年龄、性别、
# 婚姻、户口、教育、高血压、糖尿病、血脂异常；中介 5,000 次 bootstrap。
# 主模型同时报告 HC3 稳健标准误。
# ==============================================================================
source("./R/30_setup_fresh.R")
suppressPackageStartupMessages({library(sandwich); library(lmtest); library(boot); library(splines); library(survey); library(jsonlite)})
DIR_C4 <- file.path(ROOT, "output", "clean_v4")
P4 <- function(...) file.path(DIR_C4, ...)
ac <- readRDS(P4("analysis_cohort.rds"))
d3 <- readRDS(P3("cohort_derived.rds"))
log_msg("\n================ 50. v4 统计分析 ================")

# 疾病并集（V6 用）
ever_stroke <- ac$stroke_now | (num(d3$da002_8_)[match(ac$ID, d3$ID)] %in% c(1, 2, 3))
ever_memory <- ac$memory_now | (num(d3$da002_12_)[match(ac$ID, d3$ID)] %in% c(1, 2, 3))

# 构造建模数据：z 分数在每个分析样本内部计算
make_dat <- function(mask, score = ac$cog_total) {
  idx <- which(!is.na(mask) & mask)
  dd <- data.frame(
    COG = score[idx], PA = ac$physical_activity[idx], UL = ac$lifestyle_0_9[idx],
    DEP = ac$cesd_score[idx], age = ac$age[idx], male = as.integer(ac$gender[idx] == 1),
    married = as.integer(ac$marital_status[idx] == "Married/partnered"),
    agri = as.integer(ac$hukou[idx] == 1), education_level = ac$education_level[idx],
    htn = as.integer(ac$hypertension[idx] == "Yes"), dm = as.integer(ac$diabetes[idx] == "Yes"),
    dys = as.integer(ac$dyslipidemia[idx] == "Yes"), farm = ac$farm[idx],
    weight = ac$weight[idx], psu = ac$psu[idx], stringsAsFactors = FALSE)
  dd$PA1000 <- dd$PA / 1000
  dd
}
COV <- c("age", "male", "married", "agri", "education_level", "htn", "dm", "dys")
z <- function(x) as.numeric(scale(x))

# 主分析：要求所有模型变量非缺失（主样本内仅慢性病因子有少量缺失）
dd <- make_dat(ac$final)
need <- c("COG", "PA", "UL", "DEP", COV)
dd <- dd[stats::complete.cases(dd[, need]), ]
for (v in c("COG", "PA", "UL", "DEP")) dd[[paste0(v, "_z")]] <- z(dd[[v]])
N_MAIN <- nrow(dd)
log_msg("主模型样本 N = %d（主样本 14,248，模型变量完整者）", N_MAIN)

fml <- function(y, xs) as.formula(paste(y, "~", paste(xs, collapse = " + ")))
fit <- function(y, xs, data = dd) lm(fml(y, xs), data = data)
get <- function(m, term, robust = TRUE) {
  if (robust) {
    ct <- lmtest::coeftest(m, vcov. = sandwich::vcovHC(m, type = "HC3"))
    se <- ct[term, "Std. Error"]; b <- ct[term, "Estimate"]; p <- ct[term, "Pr(>|t|)"]
    df <- df.residual(m)
  } else {
    cf <- summary(m)$coefficients; se <- cf[term, "Std. Error"]; b <- cf[term, "Estimate"]
    p <- cf[term, "Pr(>|t|)"]; df <- df.residual(m)
  }
  c(beta = unname(b), se = unname(se), lo = unname(b - qt(.975, df) * se),
    hi = unname(b + qt(.975, df) * se), p = unname(p))
}
row_res <- function(model, term, a, n, r2, note = "") data.frame(
  model = model, term = term, beta = round(a["beta"], 4), se = round(a["se"], 4),
  ci_low = round(a["lo"], 4), ci_high = round(a["hi"], 4),
  p = signif(a["p"], 3), n = n, r2 = round(r2, 4), note = note, stringsAsFactors = FALSE)

MAIN <- list(); main_rows <- data.frame()
add_main <- function(model, y, xs, terms, robust = TRUE) {
  m <- fit(y, xs)
  for (tm in terms) {
    a <- get(m, tm, robust)
    main_rows <<- rbind(main_rows, row_res(model, tm, a, nobs(m), summary(m)$r.squared,
                                           if (robust) "HC3" else "OLS"))
    MAIN[[paste(model, tm)]] <<- as.list(a)
  }
  invisible(m)
}

# 相关矩阵
corm <- cor(dd[, c("PA_z", "UL_z", "DEP_z", "COG_z")])
save_csv(data.frame(variable = rownames(corm), round(corm, 3), row.names = NULL), P4("10_correlations.csv"))

# 总效应 / 相互调整
add_main("C_PA", "COG_z", c("PA_z", COV), "PA_z")
add_main("C_UL", "COG_z", c("UL_z", COV), "UL_z")
add_main("C_both", "COG_z", c("PA_z", "UL_z", COV), c("PA_z", "UL_z"))
# a 路径
add_main("A_PA", "DEP_z", c("PA_z", COV), "PA_z")
add_main("A_UL", "DEP_z", c("UL_z", COV), "UL_z")
# b 与 c'
add_main("B_PA", "COG_z", c("PA_z", "DEP_z", COV), c("DEP_z", "PA_z"))
add_main("B_UL", "COG_z", c("UL_z", "DEP_z", COV), c("DEP_z", "UL_z"))
save_csv(main_rows, P4("11_main_models.csv"))
print(main_rows[, c("model", "term", "beta", "ci_low", "ci_high", "p")], row.names = FALSE)

# ------------------------------------------------------------- 中介 bootstrap ----
# 预生成模型矩阵，使用 .lm.fit 加速；z 分数固定自主样本
cov_mm <- model.matrix(fml("COG_z", COV), data = dd)[, -1, drop = FALSE]
med_boot <- function(xvar, R = 5000) {
  x <- dd[[xvar]]
  Xa <- cbind(1, x, cov_mm)
  Xb <- cbind(1, x, dd$DEP_z, cov_mm)
  Xc <- cbind(1, x, dd$DEP_z, cov_mm)
  y <- dd$COG_z; m <- dd$DEP_z
  stat <- function(data, idx) {
    a <- .lm.fit(Xa[idx, , drop = FALSE], m[idx])$coefficients[2]
    bb <- .lm.fit(Xb[idx, , drop = FALSE], y[idx])$coefficients
    b <- bb[3]; cp <- bb[2]
    tot <- .lm.fit(Xa[idx, , drop = FALSE], y[idx])$coefficients[2]
    c(a = a, b = b, cprime = cp, total = tot, indirect = a * b)
  }
  orig <- stat(NULL, seq_len(nrow(dd)))
  bt <- boot::boot(data = dd, statistic = stat, R = R)
  log_msg("  %s bootstrap 抽样完成，计算偏倚校正百分位 CI", xvar)
  ci <- t(sapply(1:5, function(k) {
    tb <- bt$t[, k]
    z0 <- qnorm(mean(tb < orig[k], na.rm = TRUE))
    probs <- pnorm(2 * z0 + qnorm(c(.025, .975)))   # BC（不含加速度），避免 BCa 的超慢刀切影响函数
    quantile(tb, probs, na.rm = TRUE)
  }))
  rownames(ci) <- names(orig); colnames(ci) <- c("lo", "hi")
  list(orig = orig, ci = ci, boot = bt)
}
if (Sys.getenv("V4_REUSE_MED") == "1" && file.exists(P4("12_mediation.csv"))) {
  mr0 <- read.csv(P4("12_mediation.csv"), stringsAsFactors = FALSE)
  build_med <- function(nm) {
    sub <- mr0[mr0$exposure == nm, ]
    orig <- setNames(sub$estimate, sub$path)
    ci <- as.matrix(sub[, c("ci_low", "ci_high")]); rownames(ci) <- sub$path
    list(orig = orig, ci = ci)
  }
  med_PA <- build_med("PA"); med_UL <- build_med("UL")
  log_msg("复用已有 bootstrap 中介结果")
} else {
  log_msg("开始 bootstrap 中介（PA / UL，各 5000 次）...")
  med_PA <- med_boot("PA_z"); log_msg("PA 中介完成")
  med_UL <- med_boot("UL_z"); log_msg("UL 中介完成")
}
med_rows <- data.frame()
for (nm in c("PA", "UL")) {
  mr <- if (nm == "PA") med_PA else med_UL
  o <- mr$orig; ci <- mr$ci
  for (k in c("a", "b", "cprime", "total", "indirect")) {
    med_rows <- rbind(med_rows, data.frame(exposure = nm, path = k,
      estimate = round(o[[k]], 5), ci_low = round(ci[k, 1], 5), ci_high = round(ci[k, 2], 5),
      proportion = if (k == "indirect") round(o[["indirect"]] / o[["total"]], 6) else NA_real_,
      stringsAsFactors = FALSE))
  }
}
save_csv(med_rows, P4("12_mediation.csv"))
print(med_rows, row.names = FALSE)

# ------------------------------------------------------------- 非线性与调节 ----
nl_rows <- data.frame()
# 二次项（PA 以 1000 MET-min/week 为单位）
mq <- fit("COG_z", c("PA1000", "I(PA1000^2)", COV))
a1 <- get(mq, "PA1000"); a2 <- get(mq, "I(PA1000^2)")
turn <- -a1["beta"] / (2 * a2["beta"])
nl_rows <- rbind(nl_rows, row_res("Quadratic", "PA1000", a1, nobs(mq), summary(mq)$r.squared, "linear term"))
nl_rows <- rbind(nl_rows, row_res("Quadratic", "PA1000^2", a2, nobs(mq), summary(mq)$r.squared,
                                  sprintf("turning point = %.0f MET-min/week", turn * 1000)))
# RCS：与线性模型比较
m_lin <- fit("COG_z", c("PA1000", COV))
m_rcs <- lm(fml("COG_z", c("ns(PA1000, df = 3)", COV)), data = dd)
lr <- anova(m_lin, m_rcs)
nl_rows <- rbind(nl_rows, data.frame(model = "RCS_ns3", term = "nonlinearity LRT",
  beta = NA_real_, se = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
  p = signif(lr$`Pr(>F)`[2], 3), n = nobs(m_rcs), r2 = summary(m_rcs)$r.squared,
  note = sprintf("df=%d", lr$Df[2]), stringsAsFactors = FALSE))
# 教育调节（omnibus）
m_edu0 <- fit("COG_z", c("PA_z", COV))
m_edu1 <- fit("COG_z", c("PA_z * education_level", setdiff(COV, "education_level")))
e <- anova(m_edu0, m_edu1)
nl_rows <- rbind(nl_rows, data.frame(model = "Moderation", term = "PA x education (omnibus)",
  beta = NA_real_, se = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
  p = signif(e$`Pr(>F)`[2], 3), n = nobs(m_edu1), r2 = summary(m_edu1)$r.squared,
  note = sprintf("df=%d", e$Df[2]), stringsAsFactors = FALSE))
# 户口 / 务农交互
for (mod in c("agri", "farm")) {
  xs <- c("PA_z", mod, paste0("PA_z:", mod), setdiff(COV, if (mod == "agri") "agri" else character(0)))
  mm <- fit("COG_z", xs)
  a <- get(mm, paste0("PA_z:", mod))
  nl_rows <- rbind(nl_rows, row_res("Interaction", paste0("PA x ", mod), a, nobs(mm), summary(mm)$r.squared))
  for (lv in c(0, 1)) {
    ss <- dd[!is.na(dd[[mod]]) & dd[[mod]] == lv, ]
    if (nrow(ss) > 100) {
      m2 <- fit("COG_z", c("PA_z", setdiff(COV, if (mod == "agri") "agri" else character(0))), ss)
      aa <- get(m2, "PA_z")
      nl_rows <- rbind(nl_rows, row_res("Stratified", sprintf("PA slope | %s=%d", mod, lv), aa, nobs(m2), summary(m2)$r.squared))
    }
  }
}
save_csv(nl_rows, P4("14_nonlinear_moderation.csv"))
print(nl_rows[, c("model", "term", "beta", "p", "note")], row.names = FALSE)

# ------------------------------------------------------------- 加权分析 ----
sw <- dd[!is.na(dd$weight) & dd$weight > 0 & !is.na(dd$psu), ]
des <- survey::svydesign(id = ~psu, weights = ~weight, data = sw)
w_rows <- data.frame()
for (x in c("PA_z", "UL_z")) {
  g <- survey::svyglm(fml("COG_z", c(x, COV)), design = des)
  cf <- summary(g)$coefficients; b <- cf[x, "Estimate"]; se <- cf[x, "Std. Error"]
  w_rows <- rbind(w_rows, data.frame(model = "svyglm", term = x, beta = round(b, 4), se = round(se, 4),
    ci_low = round(b - 1.96 * se, 4), ci_high = round(b + 1.96 * se, 4),
    p = signif(cf[x, "Pr(>|t|)"], 3), n = nrow(sw), r2 = NA_real_,
    note = paste(length(unique(sw$psu)), "PSU"), stringsAsFactors = FALSE))
}
save_csv(w_rows, P4("15_weighted.csv"))
print(w_rows, row.names = FALSE)

# ------------------------------------------------------------- 口径敏感性 ----
variants <- list(
  V1_primary = ac$final,
  V1a_primary_drawmiss = ac$pre & ac$cog_primary_drawmiss,
  V2_wordlist_lenient = ac$pre & ac$cog_lenient_word,
  V2a_lenient_drawmiss = ac$pre & ac$cog_lenient_word_drawmiss,
  V3_relaxed_dc028 = ac$pre & ac$cog_relaxed_dc028,
  V4_strict_dc028 = ac$pre & ac$cog_strict_dc028,
  V5_primary_excl_psych = ac$final & !ac$psych_now,
  V6_primary_disease_union = (ac$age_ok & ac$hsf_ok & ac$self_ok & !ever_stroke & !ever_memory &
                              ac$demo_ok & ac$act_ok & ac$cesd_ok & ac$life_ok) & ac$cog_primary,
  V7_primary_cesd8 = (ac$age_ok & ac$hsf_ok & ac$self_ok & !ac$stroke_now & !ac$memory_now &
                      ac$demo_ok & ac$act_ok & (ac$cesd_valid_items >= 8) & ac$life_ok) & ac$cog_primary,
  V8_primary_no_disease_excl = (ac$age_ok & ac$hsf_ok & ac$self_ok & ac$demo_ok & ac$act_ok &
                                ac$cesd_ok & ac$life_ok) & ac$cog_primary)
sens_rows <- data.frame()
for (vn in names(variants)) {
  dv <- make_dat(variants[[vn]])
  dv <- dv[stats::complete.cases(dv[, c("COG", "PA", "UL", COV)]), ]
  dv$COG_z <- z(dv$COG); dv$PA_z <- z(dv$PA); dv$UL_z <- z(dv$UL)
  for (x in c("PA_z", "UL_z")) {
    m <- fit("COG_z", c(x, COV), dv); a <- get(m, x, robust = FALSE)
    sens_rows <- rbind(sens_rows, data.frame(variant = vn, exposure = x, n = nobs(m),
      beta = round(a["beta"], 4), ci_low = round(a["lo"], 4), ci_high = round(a["hi"], 4),
      p = signif(a["p"], 3), stringsAsFactors = FALSE))
  }
}
save_csv(sens_rows, P4("13_sensitivity_main_effects.csv"))
print(sens_rows, row.names = FALSE)

RES <- list(n_primary = sum(ac$final), n_model = N_MAIN, main = MAIN,
            mediation = list(PA = list(orig = med_PA$orig, ci = med_PA$ci),
                             UL = list(orig = med_UL$orig, ci = med_UL$ci)),
            weighted_n = nrow(sw))
write_json(RES, P4("analysis_results.json"), auto_unbox = TRUE, digits = 6, pretty = TRUE)
saveRDS(dd, P4("analysis_main_data.rds"))
log_msg("50 完成，结果已写入 %s", DIR_C4)
