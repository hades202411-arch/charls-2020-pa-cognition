# 05_revision_B_analysis.R —— B 组大修重分析（全部用 R）
# 覆盖编辑 #1(标准截断后主模型)、#5(去睡眠题中介)、#8(加权/放宽排除)、#10(职业变量)、#12(认知构成)
source("./R/00_setup.R")

d <- readRDS(file.path(DIR_OUT, "stage3_pa_rebuilt.rds"))
cat("analytic base:", dim(d), "\n")

# ---- 补读认知题与疾病题（用于 #12 与放宽排除敏感性） ----
extra <- haven::read_dta(file.path(DIR_DATA, "CHARLS2020_Merged_Wide.dta"),
  col_select = any_of(c("ID", paste0("dc00", 1:5), paste0("dc007_", 1:5),
                        "dc009", paste0("dc012_s", 1:10), paste0("dc013_s", 1:10),
                        paste0("da003_", 1:15, "_"))))
extra$ID <- as.character(extra$ID)
d <- merge(d, extra, by = "ID", all.x = TRUE)
cat("after merge:", dim(d), "\n")

z <- function(x) as.numeric(scale(x))
COV <- c("age","male","married","agri","edu_med","edu_high","htn","dm","dys")
d$male <- as.integer(d$gender == "Male")
d$married <- as.integer(d$marital_status == "Married")
d$agri <- as.integer(d$hukou == "Agricultural")
d$edu_med <- as.integer(d$education_level == "Medium")
d$edu_high <- as.integer(d$education_level == "High")
for (v in c("htn","dm","dys")) d[[v]] <- NA
d$htn <- as.integer(d$hypertension == "Yes")
d$dm <- as.integer(d$diabetes == "Yes")
d$dys <- as.integer(d$dyslipidemia == "Yes")
d$COG_z <- z(d$cognition_score); d$DEP_z <- z(d$depression_score)
d$UL_z <- z(d$unhealthy_lifestyle_score)
d$PA_z <- z(d$physical_activity); d$PAipaq_z <- z(d$pa_ipaq); d$PAnaive_z <- z(d$pa_naive)

fit <- function(y, xs, data = d) lm(as.formula(paste(y, "~", paste(xs, collapse = "+"))), data = data)
get <- function(m, term) {
  cf <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  c(beta = unname(cf[term, "Estimate"]), se = unname(cf[term, "Std. Error"]),
    lo = unname(ci[term, 1]), hi = unname(ci[term, 2]), p = unname(cf[term, "Pr(>|t|)"]))
}
RES <- list()

cat("\n########## B1: main models after IPAQ standard truncation (editor #1) ##########\n")
for (nm in c("PA_z","PAipaq_z","PAnaive_z")) {
  m <- fit("COG_z", c(nm, COV))
  a <- get(m, nm)
  RES[[paste0("main_", nm)]] <- as.list(a)
  cat(sprintf("  %-12s beta=%.4f [%.4f,%.4f] p=%.3g  R2=%.4f  n=%d\n",
              nm, a["beta"], a["lo"], a["hi"], a["p"], summary(m)$r.squared, nobs(m)))
}
# UL model with IPAQ-adjusted PA as sensitivity
m <- fit("COG_z", c("UL_z", COV)); a <- get(m, "UL_z")
RES$main_UL <- as.list(a)
cat(sprintf("  UL_z        beta=%.4f [%.4f,%.4f] p=%.3g\n", a["beta"],a["lo"],a["hi"],a["p"]))

cat("\n########## B2: CES-D-10 reconstruction & sleep-item removal (editor #5) ##########\n")
cesd <- paste0("dc0", 16:25)
cat("available CES-D items:", paste(cesd, collapse=","), "\n")
# CHARLS CES-D-10: 1=<1day, 2=1-2d, 3=3-4d, 4=5-7d -> 0..3; dc020 & dc023 reverse
score <- function(item) { x <- as.numeric(d[[item]]); ifelse(x %in% 1:4, x - 1, NA) }
M <- sapply(cesd, score)
M[, c("dc020","dc023")] <- 3 - M[, c("dc020","dc023")]
d$cesd_full <- rowSums(M, na.rm = FALSE)
d$cesd_nosleep <- rowSums(M[, setdiff(cesd, "dc022")], na.rm = FALSE)
cat("cesd_full vs depression_score: corr =", round(cor(d$cesd_full, d$depression_score, use="complete.obs"),4),
    " | mean diff =", round(mean(d$cesd_full - d$depression_score, na.rm=TRUE),3), "\n")
cat("cesd_full range:", range(d$cesd_full, na.rm=TRUE),
    " | cesd_nosleep range:", range(d$cesd_nosleep, na.rm=TRUE), "\n")
cat("n with valid 10-item CES-D:", sum(!is.na(d$cesd_full)), "\n")
d$DEPns_z <- z(d$cesd_nosleep); d$DEPf_z <- z(d$cesd_full)

# mediation decomposition (concurrent association decomposition, NOT causal mediation)
med <- function(x, depvar = "DEP_z") {
  a <- get(fit(depvar, c(x, COV)), x)
  b <- get(fit("COG_z", c(depvar, x, COV)), depvar)
  cp <- get(fit("COG_z", c(depvar, x, COV)), x)
  tot <- get(fit("COG_z", c(x, COV)), x)
  ab <- a["beta"]*b["beta"]
  list(a=a, b=b, cprime=cp, total=tot, indirect=ab,
       prop = if (tot["beta"] != 0) ab/tot["beta"] else NA)
}
for (x in c("PA_z","UL_z")) for (dv in c("DEP_z","DEPns_z")) {
  r <- med(x, dv)
  RES[[paste0("med_", x, "_", dv)]] <- list(
    a=as.list(r$a), b=as.list(r$b), cprime=as.list(r$cprime),
    total=as.list(r$total), indirect=r$indirect, prop=r$prop)
  cat(sprintf("  %-6s -> %-8s : a=%.4f b=%.4f c'=%.4f total=%.4f ab=%.4f prop=%.1f%%\n",
      x, dv, r$a["beta"], r$b["beta"], r$cprime["beta"], r$total["beta"],
      r$indirect, 100*r$prop))
}

cat("\n########## B3: survey-weighted design-based analysis (editor #8) ##########\n")
sw <- d[!is.na(d$INDV_weight_ad2) & d$INDV_weight_ad2 > 0 & !is.na(d$communityID), ]
cat("weighted analytic n:", nrow(sw), "| communities:", length(unique(sw$communityID)), "\n")
des <- survey::svydesign(id = ~communityID, weights = ~INDV_weight_ad2, data = sw)
for (nm in c("PA_z","PAipaq_z","UL_z")) {
  g <- survey::svyglm(as.formula(paste("COG_z ~", paste(c(nm, COV), collapse="+"))), design = des)
  cf <- summary(g)$coefficients
  cat(sprintf("  svyglm %-12s beta=%.4f se=%.4f p=%.3g\n",
      nm, cf[nm,"Estimate"], cf[nm,"Std. Error"], cf[nm,"Pr(>|t|)"]))
  RES[[paste0("weighted_", nm)]] <- list(beta=cf[nm,"Estimate"], se=cf[nm,"Std. Error"], p=cf[nm,"Pr(>|t|)"])
}

cat("\n########## B4: occupational variables instead of hukou (editor #10) ##########\n")
d$job_purpose <- as.integer(d$da037_1_ == 1)     # vigorous activity for Job Demands
d$farm <- as.integer(d$fa001 == 1)               # Has Farm Work
cat("job_purpose (vigorous=Job Demands):", table(d$job_purpose, useNA="ifany"), "\n")
cat("farm:", table(d$farm, useNA="ifany"), "\n")
for (mod in c("job_purpose","farm","agri")) {
  dd <- d; dd[[paste0("X_", mod)]] <- dd[[mod]] * dd$PA_z
  m <- fit("COG_z", c("PA_z", mod, paste0("X_", mod), setdiff(COV, if(mod=="agri") "agri" else character(0))), dd)
  a <- get(m, paste0("X_", mod))
  cat(sprintf("  PA x %-12s interaction beta=%.4f [%.4f,%.4f] p=%.3g (n=%d)\n",
      mod, a["beta"],a["lo"],a["hi"],a["p"], nobs(m)))
  RES[[paste0("interaction_", mod)]] <- as.list(a)
  # stratified slopes
  for (lv in c(0,1)) {
    s <- dd[dd[[mod]]==lv & !is.na(dd[[mod]]), ]
    if (nrow(s) > 100) {
      mm <- fit("COG_z", c("PA_z", setdiff(COV, if(mod=="agri") "agri" else character(0))), s)
      cat(sprintf("      %s=%d: n=%d beta=%.4f p=%.3g\n", mod, lv, nobs(mm),
                  get(mm,"PA_z")["beta"], get(mm,"PA_z")["p"]))
    }
  }
}

cat("\n########## B5: cognition 0-31 construction check (editor #12) ##########\n")
ori <- paste0("dc00", 1:5); s7 <- paste0("dc007_", 1:5)
imm <- paste0("dc012_s", 1:10); del <- paste0("dc013_s", 1:10)
cnt <- function(cols) rowSums(sapply(cols, function(cc) as.integer(as.numeric(d[[cc]])==1)), na.rm=TRUE)
cog31 <- cnt(ori) + cnt(s7) + cnt(unique(c(imm,del))) + as.integer(as.numeric(d$dc009)==1)
# better: separate immediate and delayed
cog31 <- cnt(ori) + cnt(s7) + as.integer(as.numeric(d$dc009)==1) + cnt(imm) + cnt(del)
cat("reconstructed 0-31 range:", range(cog31), "| mean:", round(mean(cog31),2), "\n")
cat("cognition_score (paper) range:", range(d$cognition_score), "| mean:", round(mean(d$cognition_score),2), "\n")
cat("corr reconstructed vs paper:", round(cor(cog31, d$cognition_score),4), "\n")
RES$cognition_check <- list(range=c(min(cog31),max(cog31)), mean=mean(cog31),
                            paper_range=range(d$cognition_score), corr=cor(cog31,d$cognition_score))

cat("\n########## B6: relaxed-exclusion sensitivity (editor #8) ##########\n")
w <- readRDS(file.path(DIR_OUT, "wave5_clean.rds"))
nnum <- function(x) suppressWarnings(as.numeric(x))
w$excl_stroke <- nnum(w$stroke)==1; w$excl_memory <- nnum(w$memory_disease)==1
w$cog <- nnum(w$cognition21); w$dep <- nnum(w$cesd30)
for (g in c("none","stroke","memory","both")) {
  keep <- switch(g, none=TRUE, stroke=w$excl_stroke, memory=w$excl_memory,
                 both=w$excl_stroke | w$excl_memory)
  s <- w[w$included | keep, ]
  cat(sprintf("  retain %-7s : n=%5d | cognition21 mean=%.2f | cesd30 mean=%.2f\n",
      g, nrow(s), mean(s$cog,na.rm=TRUE), mean(s$dep,na.rm=TRUE)))
}
# simple OLS on expanded sample using wave5 covariates
w$PA_days <- nnum(w$pa_vig_days) + nnum(w$pa_mod_days) + nnum(w$pa_light_days)
w$agri <- as.integer(nnum(w$hukou2)==1)
w$male <- as.integer(nnum(w$gender)==1)
for (g in c("none","both")) {
  keep <- switch(g, none=TRUE, both=w$excl_stroke | w$excl_memory)
  s <- w[w$included | keep, ]
  s <- s[!is.na(s$cog) & !is.na(s$PA_days) & !is.na(s$age), ]
  m <- lm(scale(cog) ~ scale(PA_days) + scale(as.numeric(age)) + male + agri, data=s)
  cf <- summary(m)$coefficients
  cat(sprintf("  OLS retain %-7s n=%5d PA_days beta=%.4f p=%.3g\n", g, nobs(m),
      cf["scale(PA_days)","Estimate"], cf["scale(PA_days)","Pr(>|t|)"]))
  RES[[paste0("relaxed_", g)]] <- list(n=nobs(m), beta=cf["scale(PA_days)","Estimate"], p=cf["scale(PA_days)","Pr(>|t|)"])
}

write_json(RES, file.path(DIR_OUT, "revision_B_results.json"), auto_unbox=TRUE, digits=6, pretty=TRUE)
saveRDS(d, file.path(DIR_OUT, "stage5_analysis.rds"))
cat("\nsaved revision_B_results.json / stage5_analysis.rds\n")
