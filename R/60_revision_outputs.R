# ==============================================================================
# 60_revision_outputs.R
# Reviewer-requested analyses and publication tables for the V1 primary sample.
# ==============================================================================
source("./R/30_setup_fresh.R")
suppressPackageStartupMessages({
  library(sandwich); library(lmtest); library(boot); library(splines)
  library(ggplot2); library(car)
})
DIR_C4 <- file.path(ROOT, "output", "clean_v4")
DIR_R <- file.path(DIR_C4, "revision")
dir.create(DIR_R, recursive = TRUE, showWarnings = FALSE)
PR <- function(...) file.path(DIR_R, ...)
ac <- readRDS(file.path(DIR_C4, "analysis_cohort.rds"))
d3 <- readRDS(P3("cohort_derived.rds"))
dd <- readRDS(file.path(DIR_C4, "analysis_main_data.rds"))
if (is.null(dd$ID)) dd$ID <- ac$ID[ac$final]
idx <- match(dd$ID, ac$ID)
if (anyNA(idx)) stop("ID matching failed")
stopifnot(!anyNA(idx), nrow(dd) == 14248)
COV <- c("age", "male", "married", "agri", "education_level", "htn", "dm", "dys")
z <- function(x) as.numeric(scale(x))
fml <- function(y, xs) as.formula(paste(y, "~", paste(xs, collapse = " + ")))
get <- function(m, term, robust = TRUE) {
  if (robust) {
    ct <- lmtest::coeftest(m, vcov. = sandwich::vcovHC(m, type = "HC3"))
    b <- ct[term, "Estimate"]; se <- ct[term, "Std. Error"]; p <- ct[term, "Pr(>|t|)"]
  } else {
    ct <- summary(m)$coefficients
    b <- ct[term, "Estimate"]; se <- ct[term, "Std. Error"]; p <- ct[term, "Pr(>|t|)"]
  }
  df <- df.residual(m)
  c(beta = unname(b), se = unname(se), lo = unname(b - qt(.975, df) * se),
    hi = unname(b + qt(.975, df) * se), p = unname(p))
}
resrow <- function(analysis, term, a, n = nrow(dd), r2 = NA, note = "") {
  data.frame(analysis = analysis, term = term, beta = a[["beta"]], se = a[["se"]],
             ci_low = a[["lo"]], ci_high = a[["hi"]], p = a[["p"]], n = n,
             r2 = r2, note = note, stringsAsFactors = FALSE)
}
fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "<0.001", sprintf("%.3f", p)))
fmt_est <- function(b, lo, hi) sprintf("%.4f [%.4f, %.4f]", b, lo, hi)

# Add variables required for descriptive and reviewer-requested analyses.
dd$education <- ac$education_level[idx]
dd$edu_code <- ac$edu_code[idx]
dd$gender <- ifelse(ac$gender[idx] == 1, "Male", "Female")
dd$hukou_cat <- ifelse(ac$hukou[idx] == 1, "Agricultural", "Non-agricultural")
dd$marital_cat <- ac$marital_status[idx]
dd$PA_level <- ac$physical_activity_level[idx]
dd$smoke <- ac$smoke_sc[idx]
dd$alcohol <- ac$alc_sc[idx]
dd$sleep <- ac$sleep_sc[idx]
dd$farm <- ac$farm[idx]
dd$age_group <- cut(dd$age, c(44, 59, 69, 79, Inf),
                    labels = c("45-59 years", "60-69 years", "70-79 years", ">=80 years"))
dd$lifestyle_group <- cut(dd$UL, c(-Inf, 3, 6, Inf),
                          labels = c("Low risk (0-3)", "Moderate risk (4-6)", "High risk (7-9)"))
for (v in c("htn", "dm", "dys")) dd[[paste0(v, "_cat")]] <- ifelse(dd[[v]] == 1, "Yes", "No")

# ---------------------------------------------------------------- Table 1 ----
t1 <- data.frame()
add_t1_group <- function(characteristic, var) {
  x <- dd[[var]]
  lev <- if (is.factor(x)) levels(x) else sort(unique(x[!is.na(x)]))
  pd <- if (length(lev) == 2) t.test(dd$DEP ~ x)$p.value else summary(aov(dd$DEP ~ x))[[1]][1, 5]
  pc <- if (length(lev) == 2) t.test(dd$COG ~ x)$p.value else summary(aov(dd$COG ~ x))[[1]][1, 5]
  t1 <<- rbind(t1, data.frame(Characteristic = characteristic, Category = "", N_pct = "",
    Depression_mean_SD = "", P_depression = fmt_p(pd), Cognition_mean_SD = "",
    P_cognition = fmt_p(pc), stringsAsFactors = FALSE))
  for (l in lev) {
    ii <- !is.na(x) & x == l
    t1 <<- rbind(t1, data.frame(Characteristic = "", Category = as.character(l),
      N_pct = sprintf("%d (%.1f)", sum(ii), 100 * mean(ii)),
      Depression_mean_SD = sprintf("%.2f +/- %.2f", mean(dd$DEP[ii]), sd(dd$DEP[ii])),
      P_depression = "", Cognition_mean_SD = sprintf("%.2f +/- %.2f", mean(dd$COG[ii]), sd(dd$COG[ii])),
      P_cognition = "", stringsAsFactors = FALSE))
  }
}
t1 <- rbind(t1, data.frame(Characteristic = "Overall", Category = "", N_pct = as.character(nrow(dd)),
  Depression_mean_SD = sprintf("%.2f +/- %.2f", mean(dd$DEP), sd(dd$DEP)), P_depression = "",
  Cognition_mean_SD = sprintf("%.2f +/- %.2f", mean(dd$COG), sd(dd$COG)), P_cognition = ""))
t1 <- rbind(t1, data.frame(Characteristic = "Age, years", Category = "Mean +/- SD",
  N_pct = sprintf("%.2f +/- %.2f", mean(dd$age), sd(dd$age)), Depression_mean_SD = "",
  P_depression = "", Cognition_mean_SD = "", P_cognition = ""))
add_t1_group("Sex", "gender")
add_t1_group("Age group", "age_group")
add_t1_group("Educational attainment", "education")
add_t1_group("Marital status", "marital_cat")
add_t1_group("Hukou", "hukou_cat")
add_t1_group("Hypertension", "htn_cat")
add_t1_group("Diabetes", "dm_cat")
add_t1_group("Dyslipidemia", "dys_cat")
add_t1_group("Physical activity level (IPAQ rules)", "PA_level")
add_t1_group("Unhealthy lifestyle risk", "lifestyle_group")
t1 <- rbind(t1, data.frame(Characteristic = "Physical activity, category-derived MET-min/week",
  Category = "Median [IQR]", N_pct = sprintf("%.0f [%.0f, %.0f]", median(dd$PA), quantile(dd$PA, .25), quantile(dd$PA, .75)),
  Depression_mean_SD = "", P_depression = "", Cognition_mean_SD = "", P_cognition = ""))
t1 <- rbind(t1, data.frame(Characteristic = "Unhealthy lifestyle score (0-9)", Category = "Mean +/- SD",
  N_pct = sprintf("%.2f +/- %.2f", mean(dd$UL), sd(dd$UL)), Depression_mean_SD = "",
  P_depression = "", Cognition_mean_SD = "", P_cognition = ""))
save_csv(t1, PR("Table1_characteristics.csv"))

# ---------------------------------------------------------------- Table 2 ----
vars <- c(Age = "age", `Physical activity` = "PA", `Depressive symptoms` = "DEP",
          `Cognitive function` = "COG", `Unhealthy lifestyle` = "UL")
t2 <- matrix("", length(vars), length(vars), dimnames = list(names(vars), names(vars)))
for (i in seq_along(vars)) {
  t2[i, i] <- "1.00"
  if (i > 1) for (j in 1:(i - 1)) {
    x <- dd[[vars[i]]]; y <- dd[[vars[j]]]
    r <- cor(x, y); n <- sum(complete.cases(x, y))
    zz <- atanh(r); se <- 1 / sqrt(n - 3)
    ci <- tanh(zz + c(-1, 1) * qnorm(.975) * se)
    p <- cor.test(x, y)$p.value
    stars <- ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "")))
    t2[i, j] <- sprintf("%.3f%s [%.3f, %.3f], p%s", r, stars, ci[1], ci[2],
                        ifelse(p < .001, "<0.001", sprintf("=%.3f", p)))
  }
}
t2df <- data.frame(Variable = rownames(t2), t2, row.names = NULL, check.names = FALSE)
save_csv(t2df, PR("Table2_correlations.csv"))

# ------------------------------------------------- Nonlinear dose-response ----
extra <- data.frame()
mq <- lm(fml("COG_z", c("PA1000", "I(PA1000^2)", COV)), data = dd)
a1 <- get(mq, "PA1000"); a2 <- get(mq, "I(PA1000^2)")
extra <- rbind(extra, resrow("Quadratic model", "PA per 1,000 MET-min/week (linear term)", a1, nobs(mq), summary(mq)$r.squared))
extra <- rbind(extra, resrow("Quadratic model", "PA squared", a2, nobs(mq), summary(mq)$r.squared))
V <- vcovHC(mq, type = "HC3")[c("PA1000", "I(PA1000^2)"), c("PA1000", "I(PA1000^2)")]
b1 <- coef(mq)[["PA1000"]]; b2 <- coef(mq)[["I(PA1000^2)"]]
turn <- -b1 / (2 * b2)
grad <- c(-1 / (2 * b2), b1 / (2 * b2^2))
turn_se <- sqrt(as.numeric(t(grad) %*% V %*% grad))
turn_lo <- turn - qnorm(.975) * turn_se; turn_hi <- turn + qnorm(.975) * turn_se
turn_row <- data.frame(analysis = "Quadratic model", term = "Turning point, MET-min/week",
  beta = turn * 1000, se = turn_se * 1000, ci_low = turn_lo * 1000, ci_high = turn_hi * 1000,
  p = NA, n = nobs(mq), r2 = summary(mq)$r.squared,
  note = sprintf("%d participants above point estimate; delta-method CI", sum(dd$PA1000 > turn)))
save_csv(turn_row, PR("Quadratic_turning_point.csv"))
# Natural/restricted cubic spline with knots fixed at the 10th, 50th and 90th percentiles.
knots <- as.numeric(quantile(dd$PA1000, c(.10, .50, .90)))
m_lin <- lm(fml("COG_z", c("PA1000", COV)), data = dd)
m_ns <- lm(fml("COG_z", c("ns(PA1000, knots = knots[2], Boundary.knots = knots[c(1, 3)])", COV)), data = dd)
lr <- anova(m_lin, m_ns)
spline_test <- data.frame(analysis = "Natural cubic spline", term = "Nonlinearity likelihood-ratio test",
  beta = NA, se = NA, ci_low = NA, ci_high = NA, p = lr$`Pr(>F)`[2], n = nobs(m_ns),
  r2 = summary(m_ns)$r.squared,
  note = sprintf("Knots at %.0f, %.0f, %.0f MET-min/week (10th/50th/90th percentiles); df=%d",
                 knots[1] * 1000, knots[2] * 1000, knots[3] * 1000, lr$Df[2]))
save_csv(spline_test, PR("Spline_test.csv"))
# Categorical PA: all pairwise contrasts and ordinal trend.
dd$PA_level <- factor(dd$PA_level, levels = c("Low", "Moderate", "High"))
mc <- lm(fml("COG_z", c("PA_level", COV)), data = dd)
for (tm in c("PA_levelModerate", "PA_levelHigh")) {
  extra <- rbind(extra, resrow("Categorical PA", paste0(tm, " vs Low"), get(mc, tm), nobs(mc), summary(mc)$r.squared))
}
cf <- coef(mc); Vc <- vcovHC(mc, type = "HC3")
con <- rep(0, length(cf)); names(con) <- names(cf)
con["PA_levelModerate"] <- 1; con["PA_levelHigh"] <- -1
est <- sum(con * cf); se <- sqrt(as.numeric(t(con) %*% Vc %*% con))
tstat <- est / se; p <- 2 * pt(-abs(tstat), df.residual(mc))
a_mh <- c(beta = est, se = se, lo = est - qt(.975, df.residual(mc)) * se,
          hi = est + qt(.975, df.residual(mc)) * se, p = p)
extra <- rbind(extra, resrow("Categorical PA", "Moderate vs High", a_mh, nobs(mc), summary(mc)$r.squared))
dd$PA_trend <- as.numeric(dd$PA_level) - 1
mt <- lm(fml("COG_z", c("PA_trend", COV)), data = dd)
extra <- rbind(extra, resrow("Categorical PA", "Ordinal trend (Low=0, Moderate=1, High=2)", get(mt, "PA_trend"), nobs(mt), summary(mt)$r.squared))
save_csv(extra, PR("Nonlinear_categorical_models.csv"))

# Spline prediction figure with other covariates fixed at observed means/modes.
new <- dd[rep(1, 200), ]
new$PA1000 <- seq(min(dd$PA1000), max(dd$PA1000), length.out = 200)
for (v in c("age", "male", "married", "agri", "htn", "dm", "dys")) new[[v]] <- mean(dd[[v]], na.rm = TRUE)
new$education_level <- dd$education_level[1]
pred <- predict(m_ns, newdata = new, se.fit = TRUE)
plotd <- data.frame(PA = new$PA1000 * 1000, fit = pred$fit,
                    lo = pred$fit - 1.96 * pred$se.fit, hi = pred$fit + 1.96 * pred$se.fit)
p <- ggplot(plotd, aes(PA, fit)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#9ECAE1", alpha = .35) +
  geom_line(color = "#08519C", linewidth = 1) +
  geom_vline(xintercept = knots * 1000, linetype = 3, color = "grey50") +
  labs(x = "Category-derived physical activity (MET-min/week)",
       y = "Adjusted standardized cognitive score",
       title = "Natural cubic spline for physical activity and cognitive function",
       subtitle = "Knots at the 10th, 50th and 90th percentiles; covariate-adjusted prediction") +
  theme_classic(base_size = 11)
ggsave(PR("FigureS3_spline.png"), p, width = 8, height = 5.2, dpi = 400)

# --------------------------------------------- Lifestyle component models ----
dd$smoke_z <- z(dd$smoke); dd$alcohol_z <- z(dd$alcohol); dd$sleep_z <- z(dd$sleep)
comp <- data.frame()
for (y in c("DEP_z", "COG_z")) {
  m <- lm(fml(y, c("smoke_z", "alcohol_z", "sleep_z", COV)), data = dd)
  for (tm in c("smoke_z", "alcohol_z", "sleep_z")) {
    comp <- rbind(comp, resrow(y, tm, get(m, tm), nobs(m), summary(m)$r.squared,
                               "Mutually adjusted lifestyle components"))
  }
}
save_csv(comp, PR("Lifestyle_component_models.csv"))
# Alternative alcohol specification: never, infrequent/former, monthly-weekly, daily.
j3 <- match(dd$ID, d3$ID)
a51 <- num(d3$da051)[j3]; a52 <- num(d3$da052)[j3]
dd$alcohol_cat <- ifelse(a51 == 3, "Never",
                  ifelse(a51 == 2, "Former or less than monthly",
                  ifelse(a51 == 1 & a52 %in% 1:5, "Monthly to 4-6 times/week",
                  ifelse(a51 == 1 & a52 %in% 6:8, "Once daily or more", NA))))
dd$alcohol_cat <- factor(dd$alcohol_cat, levels = c("Never", "Former or less than monthly",
                                                    "Monthly to 4-6 times/week", "Once daily or more"))
alt <- data.frame()
for (y in c("DEP_z", "COG_z")) {
  m <- lm(fml(y, c("smoke_z", "sleep_z", "alcohol_cat", COV)), data = dd)
  for (tm in grep("^alcohol_cat", names(coef(m)), value = TRUE)) {
    alt <- rbind(alt, resrow(y, tm, get(m, tm), nobs(m), summary(m)$r.squared,
                             "Alternative categorical alcohol coding"))
  }
}
save_csv(alt, PR("Alcohol_alternative_coding.csv"))

# ------------------------------------------------- Suppression block models ----
blocks <- list(
  "Unadjusted" = character(0),
  "+ Age and sex" = c("age", "male"),
  "+ Marital status and hukou" = c("age", "male", "married", "agri"),
  "+ Education" = c("age", "male", "married", "agri", "education_level"),
  "+ Chronic conditions" = COV)
supp <- data.frame()
for (nm in names(blocks)) {
  m <- lm(fml("DEP_z", c("UL_z", blocks[[nm]])), data = dd)
  a <- get(m, "UL_z")
  supp <- rbind(supp, data.frame(model = nm, beta = a[["beta"]], se = a[["se"]],
    ci_low = a[["lo"]], ci_high = a[["hi"]], p = a[["p"]], n = nobs(m),
    r2 = summary(m)$r.squared, stringsAsFactors = FALSE))
}
save_csv(supp, PR("Suppression_block_models.csv"))

# ------------------------------------------- Sleep-item-free CES-D mediation ----
CD <- matrix(sapply(paste0("dc0", 16:25), function(v) num(d3[[v]])[j3]), nrow = nrow(dd))
CDR <- CD - 1
CDR[, c(5, 8)] <- 3 - CDR[, c(5, 8)]
stopifnot(!anyNA(CDR))
dep9 <- rowSums(CDR[, -7, drop = FALSE])  # dc022 (restless sleep) removed
DEP9_z <- z(dep9)
cov_mm <- model.matrix(fml("COG_z", COV), data = dd)[, -1, drop = FALSE]
Xa <- cbind(1, dd$UL_z, cov_mm)
Xb <- cbind(1, dd$UL_z, DEP9_z, cov_mm)
ystat <- dd$COG_z; mstat <- DEP9_z
stat9 <- function(data, ii) {
  a <- .lm.fit(Xa[ii, , drop = FALSE], mstat[ii])$coefficients[2]
  bb <- .lm.fit(Xb[ii, , drop = FALSE], ystat[ii])$coefficients
  tot <- .lm.fit(Xa[ii, , drop = FALSE], ystat[ii])$coefficients[2]
  c(a = a, b = bb[3], cprime = bb[2], total = tot, indirect = a * bb[3])
}
set.seed(20261221)
orig9 <- stat9(NULL, seq_len(nrow(dd)))
bt9 <- boot(data = dd, statistic = stat9, R = 5000)
ci9 <- t(sapply(1:5, function(k) {
  tb <- bt9$t[, k]; z0 <- qnorm(mean(tb < orig9[k], na.rm = TRUE))
  quantile(tb, pnorm(2 * z0 + qnorm(c(.025, .975))), na.rm = TRUE)
}))
med9 <- data.frame(path = names(orig9), estimate = as.numeric(orig9),
  ci_low = ci9[, 1], ci_high = ci9[, 2],
  proportion = c(NA, NA, NA, NA, orig9[["indirect"]] / orig9[["total"]]))
save_csv(med9, PR("Mediation_CESD_without_sleep_item.csv"))

# -------------------------------------- Alternative PA duration assignments ----
PA_alt <- matrix(NA_real_, nrow(dd), 3); MET <- c(8, 4, 3.3)
for (i in 1:3) {
  g <- num(d3[[paste0("da032_", i, "_")]])[j3]
  days <- num(d3[[paste0("da033_", i, "_")]])[j3]
  aa <- num(d3[[paste0("da034_", i, "_")]])[j3]
  bb <- num(d3[[paste0("da035_", i, "_")]])[j3]
  cc <- num(d3[[paste0("da036_", i, "_")]])[j3]
  bin <- rep(NA_integer_, nrow(dd)); mm <- rep(NA_real_, nrow(dd))
  bin[g == 1 & aa == 1 & bb == 1] <- 1; bin[g == 1 & aa == 1 & bb == 2] <- 2
  bin[g == 1 & aa == 2 & cc == 1] <- 3; bin[g == 1 & aa == 2 & cc == 2] <- 4
  bin[g == 2] <- 0
  mm[bin == 1] <- 15; mm[bin == 2] <- 75; mm[bin == 3] <- 180; mm[bin == 4] <- 240; mm[bin == 0] <- 0
  PA_alt[, i] <- ifelse(bin == 0, 0, days * pmin(mm, 180) * MET[i])
}
dd$PA_alt <- rowSums(PA_alt)
dd$PA_alt_z <- z(dd$PA_alt)
altpa <- data.frame()
for (y in c("COG_z", "DEP_z")) {
  m <- lm(fml(y, c("PA_alt_z", COV)), data = dd)
  altpa <- rbind(altpa, resrow(y, "PA alternative duration coding", get(m, "PA_alt_z"), nobs(m), summary(m)$r.squared,
                               "15/75/180/240 min; 180 min/day truncation"))
}
save_csv(altpa, PR("Alternative_PA_duration_coding.csv"))

# --------------------------------------------- Education ordinal sensitivity ----
dd$edu_ordinal_z <- z(dd$edu_code)
me0 <- lm(fml("COG_z", c("PA_z", "edu_ordinal_z", setdiff(COV, "education_level"))), data = dd)
me1 <- lm(fml("COG_z", c("PA_z * edu_ordinal_z", setdiff(COV, "education_level"))), data = dd)
edusens <- resrow("Education interaction", "PA x ordinal education code (1-11)",
                  get(me1, "PA_z:edu_ordinal_z"), nobs(me1), summary(me1)$r.squared,
                  "Exact years of schooling unavailable in the public categorical items")
save_csv(edusens, PR("Education_ordinal_interaction.csv"))

# --------------------------------------------------------- Diagnostics etc. ----
m_pa <- lm(fml("COG_z", c("PA_z", COV)), data = dd)
m_ul <- lm(fml("COG_z", c("UL_z", COV)), data = dd)
vif_pa <- car::vif(m_pa); vif_ul <- car::vif(m_ul)
diag <- data.frame(
  statistic = c("N", "R2 PA total-association model", "R2 UL total-association model",
                "Maximum GVIF PA model", "Maximum GVIF UL model", "Maximum Cook distance PA model",
                "CES-D-10 Cronbach alpha", "PA zero values, n", "PA values at standard truncated maximum 19278, n"),
  value = c(nrow(dd), summary(m_pa)$r.squared, summary(m_ul)$r.squared,
            max(vif_pa[, "GVIF"]), max(vif_ul[, "GVIF"]), max(cooks.distance(m_pa)),
            (10 / 9) * (1 - sum(apply(CDR, 2, var)) / var(rowSums(CDR))),
            sum(dd$PA == 0), sum(abs(dd$PA - 19278) < 1e-6)))
save_csv(diag, PR("Regression_diagnostics.csv"))
pa_dist <- data.frame(statistic = c("N", "Mean", "SD", "Median", "Q1", "Q3", "Minimum", "Maximum", "Zero, n", "Zero, %"),
  value = c(nrow(dd), mean(dd$PA), sd(dd$PA), median(dd$PA), quantile(dd$PA, .25), quantile(dd$PA, .75),
            min(dd$PA), max(dd$PA), sum(dd$PA == 0), 100 * mean(dd$PA == 0)))
save_csv(pa_dist, PR("PA_distribution_summary.csv"))

# ------------------------------------------------------------- Main figures ----
main <- read.csv(file.path(DIR_C4, "11_main_models.csv"))
med <- read.csv(file.path(DIR_C4, "12_mediation.csv"))
getm <- function(model, term) main[main$model == model & main$term == term, ][1, ]
geti <- function(exposure, path) med[med$exposure == exposure & med$path == path, ][1, ]
rows <- list(
  list("PA -> cognition (total association)", getm("C_PA", "PA_z"), "Cognition", "Total"),
  list("Unhealthy lifestyle -> cognition (total association)", getm("C_UL", "UL_z"), "Cognition", "Total"),
  list("PA -> depressive symptoms (a)", getm("A_PA", "PA_z"), "Depressive symptoms", "a"),
  list("Unhealthy lifestyle -> depressive symptoms (a)", getm("A_UL", "UL_z"), "Depressive symptoms", "a"),
  list("Depressive symptoms -> cognition (PA model, b)", getm("B_PA", "DEP_z"), "Cognition", "b"),
  list("Depressive symptoms -> cognition (lifestyle model, b)", getm("B_UL", "DEP_z"), "Cognition", "b"),
  list("PA -> cognition (direct association, c')", getm("B_PA", "PA_z"), "Cognition", "Direct"),
  list("Unhealthy lifestyle -> cognition (direct association, c')", getm("B_UL", "UL_z"), "Cognition", "Direct"),
  list("PA indirect association via depressive symptoms", geti("PA", "indirect"), "Cognition", "Indirect"),
  list("Lifestyle indirect association via depressive symptoms", geti("UL", "indirect"), "Cognition", "Indirect")
)
fp <- do.call(rbind, lapply(rows, function(x) {
  est <- if (!is.null(x[[2]]$beta)) x[[2]]$beta else x[[2]]$estimate
  data.frame(label = x[[1]], beta = est, lo = x[[2]]$ci_low, hi = x[[2]]$ci_high,
             outcome = x[[3]], type = x[[4]])
}))
fp$label <- factor(fp$label, levels = rev(fp$label))
fp$text <- sprintf("%.4f [%.4f, %.4f]", fp$beta, fp$lo, fp$hi)
p <- ggplot(fp, aes(beta, label, color = outcome, shape = type)) +
  geom_vline(xintercept = 0, linetype = 2, color = "grey45") +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = .18, linewidth = .65) +
  geom_point(size = 2.5) +
  geom_text(aes(x = hi, label = text), hjust = -.08, size = 3.1, show.legend = FALSE) +
  scale_color_manual(values = c("Cognition" = "#2166AC", "Depressive symptoms" = "#B2182B")) +
  coord_cartesian(xlim = c(-.23, .27), clip = "off") +
  labs(x = "Standardized beta (95% CI)", y = NULL, color = "Outcome", shape = "Estimate",
       title = "Standardized associations for cognitive function and depressive symptoms",
       subtitle = "N = 14,248; covariate-adjusted models; indirect associations use 5,000 bootstrap resamples") +
  theme_classic(base_size = 10.5) + theme(plot.margin = margin(8, 115, 8, 8), legend.position = "bottom")
ggsave(PR("Figure1_forest_plot.png"), p, width = 11.5, height = 7.2, dpi = 400)

p <- ggplot(dd, aes(PA)) + geom_histogram(bins = 55, fill = "#6BAED6", color = "white", linewidth = .2) +
  labs(x = "Category-derived physical activity (MET-min/week)", y = "Participants",
       title = "Distribution of physical activity in the primary analytic sample",
       subtitle = sprintf("N = 14,248; median = %.0f; IQR = %.0f-%.0f; maximum = %.0f after domain-specific truncation",
                          median(dd$PA), quantile(dd$PA, .25), quantile(dd$PA, .75), max(dd$PA))) +
  theme_classic(base_size = 11)
ggsave(PR("FigureS2_PA_histogram.png"), p, width = 8.5, height = 5.2, dpi = 400)

saveRDS(dd, PR("revision_analysis_data.rds"))
log_msg("60 revision outputs completed: %s", DIR_R)
