# 03_pa_cap_and_IPAQ.R —— 验证 17,940.75 的 cap 规则；按 IPAQ 标准截断重建 PA
source("./R/00_setup.R")
j <- readRDS(file.path(DIR_OUT, "stage2_joined.rds"))

cat("===== STEP 1: exact rule from 02 =====\n")
# minutes*MET per day for (intensity, bin): bin 1..4
V <- list(c(120, 360, 1440, 1920),      # vigorous  8.0 MET x 15/45/180/240 min
          c(60,  180, 720,  960),       # moderate  4.0 MET x ...
          c(49.5,148.5,594, 792))      # light     3.3 MET x ...
naive <- rep(0, nrow(j))
for (i in 1:3) {
  b <- j[[paste0("bin", i)]]; dd <- j[[paste0("days", i)]]
  ok <- !is.na(b) & b > 0 & !is.na(dd)
  naive[ok] <- naive[ok] + V[[i]][b[ok]] * dd[ok]
}
j$pa_naive <- naive
pa <- j$physical_activity
cat("naive range:", range(naive, na.rm = TRUE), "\n")
cat("pa range   :", range(pa, na.rm = TRUE), "\n")
cat("exact match naive==pa (tol .01):", sum(abs(naive - pa) < .01, na.rm = TRUE), "/", sum(!is.na(pa)), "\n")

CAP <- 17940.75
cat("\n===== STEP 2: is 17,940.75 a cap? =====\n")
cat("n with naive > CAP:", sum(naive > CAP, na.rm = TRUE), "\n")
cat("n with pa == CAP  :", sum(abs(pa - CAP) < .01, na.rm = TRUE), "\n")
cat("agreement pmin(naive,CAP)==pa :",
    sum(abs(pmin(naive, CAP) - pa) < .01, na.rm = TRUE), "/", sum(!is.na(pa)), "\n")
q <- quantile(naive, probs = c(.90,.93,.94,.95,.96,.97,.98,.99), na.rm = TRUE)
print(round(q, 2))
cat("CAP as quantile of naive: ~", round(mean(naive <= CAP, na.rm = TRUE), 4), "\n")
cat("CAP / 7 =", CAP/7, " | CAP / 3.3 =", CAP/3.3, " | CAP / 0.75 =", CAP/0.75, "\n")
# check IF the cap corresponds to an IPAQ-style 180 min/day truncation total
cat("IPAQ 180min/day cap total =", 7*(8*180 + 4*180 + 3.3*180), "\n")

cat("\n===== STEP 3: IPAQ standard cleaning & truncation =====\n")
# IPAQ Guidelines for Data Processing and Analysis (www.ipaq.ki.se):
#  (a) only bouts >= 10 minutes count (CHARLS DA032 already enforces this)
#  (b) truncate each intensity's minutes/day at 180 min (3 h)
#  (c) MET weights: vigorous 8.0, moderate 4.0, walking/light 3.3
#  (d) no additional cap on total MET-min/week beyond (b)
MINUTES <- c(15, 45, 180, 240)
MET <- c(8, 4, 3.3)
pa_ipaq <- rep(0, nrow(j))
dom <- matrix(0, nrow(j), 3)
for (i in 1:3) {
  b <- j[[paste0("bin", i)]]; dd <- j[[paste0("days", i)]]
  ok <- !is.na(b) & b > 0 & !is.na(dd)
  mins <- pmin(MINUTES[b[ok]], 180)          # (b) 180 min/day truncation
  v <- mins * MET[i] * dd[ok]
  dom[ok, i] <- v
  pa_ipaq[ok] <- pa_ipaq[ok] + v
}
j$pa_ipaq <- pa_ipaq
cat("IPAQ-reconstructed range:", range(pa_ipaq, na.rm = TRUE), "\n")
cat("theoretical max under 180min/day cap:", 7*sum(MET*180), "\n")
cat("n affected by 180min truncation (naive_ipaq_untruncated differs):",
    sum(naive > pa_ipaq + .01, na.rm = TRUE), "\n")
cat("n at IPAQ max:", sum(abs(pa_ipaq - 7*sum(MET*180)) < .01, na.rm = TRUE), "\n")
cat("correlation naive vs ipaq:", cor(naive, pa_ipaq), "\n")
cat("correlation pa(analysis) vs ipaq:", cor(pa, pa_ipaq, use = "complete.obs"), "\n")
cat("mean/SD  analysis:", round(mean(pa),2), round(sd(pa),2), "\n")
cat("mean/SD  IPAQ    :", round(mean(pa_ipaq),2), round(sd(pa_ipaq),2), "\n")
cat("mean/SD  naive   :", round(mean(naive),2), round(sd(naive),2), "\n")

cat("\n===== STEP 4: distribution table (editor #1 asks histogram/table in supplement) =====\n")
brks <- c(-1, 0, 600, 3000, 6000, 9000, 12000, 15000, 18000, 30000)
tab <- data.frame(
  bin = c("=0", "(0,600]", "(600,3000]", "(3000,6000]", "(6000,9000]",
          "(9000,12000]", "(12000,15000]", "(15000,18000]", ">18000"),
  n_analysis = as.integer(table(cut(pa, brks, include.lowest = TRUE))),
  n_ipaq     = as.integer(table(cut(pa_ipaq, brks, include.lowest = TRUE))),
  n_naive    = as.integer(table(cut(naive, brks, include.lowest = TRUE)))
)
print(tab)
write.csv(tab, file.path(DIR_OUT, "supp_table_S1_PA_distribution.csv"), row.names = FALSE)

cat("\n===== STEP 5: purpose-of-activity (editor #10 occupational hypothesis) =====\n")
cat("da037_1_ (purpose for vigorous) among analytic sample:\n")
print(table(j$da037_1_[!is.na(j$physical_activity)], useNA = "ifany"))
cat("da037_1_ == 1 (Job Demands) by hukou:\n")
print(table(j$hukou[!is.na(j$physical_activity)], j$da037_1_[!is.na(j$physical_activity)] == 1, useNA = "ifany"))
cat("fa001 (Has Farm Work) distribution:\n"); print(table(j$fa001, useNA = "ifany"))

saveRDS(j, file.path(DIR_OUT, "stage3_pa_rebuilt.rds"))
write_json(list(
  minutes_per_bin = MINUTES, met = MET,
  implied_daily_metmin = V,
  cap = CAP, n_above_cap_naive = sum(naive > CAP, na.rm = TRUE),
  n_pa_equal_cap = sum(abs(pa - CAP) < .01, na.rm = TRUE),
  cap_is_pmin = sum(abs(pmin(naive, CAP) - pa) < .01, na.rm = TRUE),
  cap_quantile_of_naive = mean(naive <= CAP, na.rm = TRUE),
  ipaq_180_cap_max = 7*sum(MET*180),
  n_ipaq_max = sum(abs(pa_ipaq - 7*sum(MET*180)) < .01, na.rm = TRUE),
  mean_sd = list(analysis = c(mean(pa), sd(pa)), naive = c(mean(naive), sd(naive)),
                 ipaq = c(mean(pa_ipaq), sd(pa_ipaq))),
  n_truncated = sum(naive > pa_ipaq + .01, na.rm = TRUE)
), file.path(DIR_OUT, "pa_cap_rules.json"), auto_unbox = TRUE, digits = 6, pretty = TRUE)
cat("\nsaved stage3_pa_rebuilt.rds / supp_table_S1_PA_distribution.csv / pa_cap_rules.json\n")
