# 04_clean_and_flow.R —— 纳排流程重建、纳入 vs 排除比较、CES-D/认知口径核对
# 对应编辑 #8/#9/#12 与 Reviewer 1 Major 6、Reviewer 2 #3/#4/#7
source("./R/00_setup.R")

w <- data.table::fread(file.path(DIR_DATA, "wave5_utf8.csv"), encoding = "UTF-8",
                       colClasses = list(character = c("ID","householdID","communityID")))
cat("wave5:", dim(w), "\n")
cat("\n===== value distributions of key variables =====\n")
for (v in c("age","gender","education","hukou2","marital","stroke","memory_disease",
            "hypertension","diabetes","dyslipidemia","cancer","heart",
            "pa_vig_days","cesd30","cognition21","night_sleep","smoking","drinking")) {
  x <- w[[v]]
  cat(sprintf("%-18s n=%5d  missing=%5d  unique=%3d  range=%.6s..%.6s  first=%s\n",
      v, length(x), sum(is.na(x) | x==""), length(unique(x)),
      as.character(min(x, na.rm=TRUE)), as.character(max(x, na.rm=TRUE)),
      paste(head(unique(x),4), collapse=",")))
}

cat("\n===== reconstruct exclusion flow (editor #8) =====\n")
# health_data analytic IDs
h <- openxlsx::read.xlsx(file.path(DIR_DATA, "health_data.xlsx")); h$ID <- as.character(h$ID)
w$ID <- as.character(w$ID)
w$included <- w$ID %in% h$ID
cat("analytic IDs matched in wave5:", sum(w$included), "of", length(h$ID), "\n")
cat("wave5 excluded:", sum(!w$included), "\n")

# candidate exclusion flags (sequential, matching editor's listed order)
num <- function(x) suppressWarnings(as.numeric(x))
w$age_n <- num(w$age)
flag <- function(name, cond) {
  f <- !is.na(cond) & cond
  cat(sprintf("  %-42s flagged=%5d | of these not-in-analytic=%5d | overlap with analytic=%5d\n",
              name, sum(f), sum(f & !w$included), sum(f & w$included)))
  f
}
f_demo <- flag("missing core demographics", is.na(w$age_n) | is.na(num(w$gender)) |
                 is.na(w$education) | w$education=="" | is.na(w$hukou2) | w$hukou2=="")
f_severe <- flag("severe comorbidity (cancer/heart/etc)", w$cancer %in% c("1","是") |
                   w$heart %in% c("1","是"))
f_memory <- flag("memory-related disease", w$memory_disease %in% c("1","是"))
f_stroke <- flag("stroke", w$stroke %in% c("1","是"))
f_age <- flag("age < 45", w$age_n < 45)
f_missing <- flag("missing key variables", is.na(num(w$cesd30)) | is.na(num(w$cognition21)) |
                    is.na(num(w$night_sleep)) | is.na(num(w$pa_vig_days)) &
                    is.na(num(w$pa_mod_days)) & is.na(num(w$pa_light_days)))

cat("\neditor's numbers: 1583 / 583 / 847 / 1045 / 87 / 5409 excluded sequentially -> 9841\n")
cat("note: overlapping exclusions; counts above are marginal flags, not sequential.\n")

cat("\n===== included vs excluded comparison (editor #8 explicitly requires this) =====\n")
vars <- c("age","gender","education","hukou2","marital","hypertension","diabetes",
          "dyslipidemia","stroke","memory_disease","cesd30","cognition21","night_sleep")
cmp <- data.frame()
for (v in vars) {
  x <- w[[v]]
  if (v == "age" || v %in% c("cesd30","cognition21","night_sleep")) {
    xn <- num(x)
    a <- xn[w$included]; b <- xn[!w$included]
    tt <- t.test(a, b)
    cmp <- rbind(cmp, data.frame(variable=v,
      included=sprintf("%.2f (%.2f)", mean(a,na.rm=TRUE), sd(a,na.rm=TRUE)),
      excluded=sprintf("%.2f (%.2f)", mean(b,na.rm=TRUE), sd(b,na.rm=TRUE)),
      test="t-test", p=sprintf("%.3g", tt$p.value)))
  } else {
    tb <- table(factor(x, exclude=NULL), w$included)
    p <- tryCatch(chisq.test(tb[,-3, drop=FALSE])$p.value, error=function(e) NA)
    cmp <- rbind(cmp, data.frame(variable=v,
      included=paste(sprintf("%s:%.1f%%", rownames(tb),
         100*tb[,2]/max(1,sum(tb[,2]))), collapse="; "),
      excluded=paste(sprintf("%s:%.1f%%", rownames(tb),
         100*tb[,1]/max(1,sum(tb[,1]))), collapse="; "),
      test="chi-square", p=sprintf("%.3g", p)))
  }
}
print(cmp, row.names=FALSE)
write.csv(cmp, file.path(DIR_OUT, "supp_table_S2_included_vs_excluded.csv"), row.names=FALSE)

cat("\n===== CES-D / cognition / measurement overlap (#5, #12) =====\n")
cat("CES-D-30 in wave5: mean/sd/range:",
    round(mean(num(w$cesd30),na.rm=TRUE),2), round(sd(num(w$cesd30),na.rm=TRUE),2),
    paste(range(num(w$cesd30),na.rm=TRUE), collapse="-"), "\n")
cat("cognition21 in wave5: mean/sd/range:",
    round(mean(num(w$cognition21),na.rm=TRUE),2), round(sd(num(w$cognition21),na.rm=TRUE),2),
    paste(range(num(w$cognition21),na.rm=TRUE), collapse="-"), "\n")
cat("mental11 + 2*word recall == cognition21? (approx) \n")
mm <- num(w$mental11); ww <- num(w$cog_word); cc <- num(w$cognition21)
cat("  mental11+word:", round(mean(mm+ww,na.rm=TRUE),2), " cognition21:", round(mean(cc,na.rm=TRUE),2),
    " corr:", round(cor(mm+ww,cc,use="complete.obs"),4), "\n")

cat("\n===== save cleaned wave5 =====\n")
saveRDS(w, file.path(DIR_OUT, "wave5_clean.rds"))
cat("saved wave5_clean.rds / supp_table_S2_included_vs_excluded.csv\n")
