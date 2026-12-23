# 02_reconstruct_pa.R —— 从 CHARLS 2020 原始题反推 PA 赋值规则 + IPAQ 标准清洗截断
# 对应编辑意见 #1/#2/#9/#12 与 Reviewer 1 Major 1-2、Reviewer 2 #9
source("./R/00_setup.R")

cat("\n===== STEP 1: read source columns =====\n")
pa_cols <- c(paste0("da032_", 1:3, "_"), paste0("da033_", 1:3, "_"),
             paste0("da034_", 1:3, "_"), paste0("da035_", 1:3, "_"),
             paste0("da036_", 1:3, "_"), paste0("da037_", 1:3, "_"),
             "da030","da031","da046","da047","da050_1","da051","da052",
             "fa001","fa004","ba001","ba002","ba003_1","ba009","ba010","ba011",
             "INDV_weight","INDV_weight_ad2","HH_weight","died","crosssection",
             "dc016","dc017","dc018","dc019","dc020","dc021","dc022","dc023","dc024","dc025")
keep <- c("ID","householdID","communityID","_src_DEM","_src_WGT", pa_cols)
d <- haven::read_dta(file.path(DIR_DATA, "CHARLS2020_Merged_Wide.dta"), col_select = all_of(keep))
cat("merged dta selected:", dim(d), "\n")

h <- openxlsx::read.xlsx(file.path(DIR_DATA, "health_data.xlsx"))
cat("health_data:", dim(h), "\n")
cat("health_data ID sample:", head(as.character(h$ID), 3), "\n")
cat("dta ID sample        :", head(d$ID, 3), "\n")

# normalize ID
d$ID <- as.character(d$ID); h$ID <- as.character(h$ID)
j <- merge(d, h[, c("ID","physical_activity","physical_activity_level",
                    "depression_score","cognition_score","unhealthy_lifestyle_score",
                    "age","gender","hukou","education_level","marital_status",
                    "hypertension","diabetes","dyslipidemia")], by = "ID", all.x = FALSE)
cat("merged with analysis table:", nrow(j), " | with physical_activity:", sum(!is.na(j$physical_activity)), "\n")

cat("\n===== STEP 2: duration-category structure =====\n")
# For each intensity i (1=vigorous, 2=moderate, 3=light), derive 4 ordered duration bins
# da034=1 (<2h) then da035: 1 <30min, 2 >=30min ; da034=2 (>=2h) then da036: 1 <4h, 2 >=4h
for (i in 1:3) {
  g032 <- j[[paste0("da032_", i, "_")]]
  g034 <- j[[paste0("da034_", i, "_")]]
  g035 <- j[[paste0("da035_", i, "_")]]
  g036 <- j[[paste0("da036_", i, "_")]]
  bin <- rep(NA_integer_, nrow(j))
  bin[g032 == 1 & g034 == 1 & g035 == 1] <- 1   # <30 min
  bin[g032 == 1 & g034 == 1 & g035 == 2] <- 2   # 30 min - <2h
  bin[g032 == 1 & g034 == 2 & g036 == 1] <- 3   # 2h - <4h
  bin[g032 == 1 & g034 == 2 & g036 == 2] <- 4   # >=4h
  bin[g032 == 2] <- 0                            # no such activity
  j[[paste0("bin", i)]] <- bin
  j[[paste0("days", i)]] <- j[[paste0("da033_", i, "_")]]
}
cat("bin distribution (intensity 1/2/3):\n")
for (i in 1:3) print(table(j[[paste0("bin", i)]], useNA = "ifany"))

cat("\n===== STEP 3: reproduce the identical maximum 17,940.75 =====\n")
mx <- max(j$physical_activity, na.rm = TRUE)
cat("max physical_activity in analysis table:", mx, "\n")
ceil <- j[!is.na(j$physical_activity) & abs(j$physical_activity - mx) < 1e-6, ]
cat("n at ceiling:", nrow(ceil), "\n")
cat("ceiling group: bin/day/purpose patterns (vigorous/moderate/light)\n")
print(head(ceil[, c("bin1","days1","bin2","days2","bin3","days3",
                    "da037_1_","da037_2_","da037_3_","physical_activity")], 12))
cat("\nunique ceiling patterns:\n")
print(unique(ceil[, c("bin1","days1","bin2","days2","bin3","days3")]))

cat("\n===== STEP 4: infer minutes x MET per (intensity, bin) =====\n")
# Use respondents with EXACTLY ONE intensity present -> PA = days * (minutes*MET)
n_int <- (j$bin1 > 0) + (j$bin2 > 0) + (j$bin3 > 0)
one <- j[n_int == 1 & !is.na(j$physical_activity) & j$physical_activity > 0, ]
cat("single-intensity respondents:", nrow(one), "\n")
rec <- data.frame()
for (i in 1:3) {
  s <- one[one[[paste0("bin", i)]] > 0, ]
  s$ratio <- s$physical_activity / s[[paste0("days", i)]]
  t <- aggregate(ratio ~ bin, data = data.frame(bin = s[[paste0("bin", i)]], ratio = s$ratio),
                 FUN = function(x) c(median = median(x), n = length(x), min = min(x), max = max(x)))
  if (nrow(t)) {
    tt <- data.frame(intensity = i, bin = t$bin, value = t$ratio[, "median"],
                     n = t$ratio[, "n"], min = t$ratio[, "min"], max = t$ratio[, "max"])
    rec <- rbind(rec, tt)
  }
}
print(rec)
cat("\n=> value = minutes_per_day * MET_coefficient for that bin\n")

# Solve MET coefficients by assuming standard minutes midpoints, report implied METs
mins_guess <- c(15, 75, 180, 240)
cat("\nimplied MET if minutes bin = c(15,75,180,240):\n")
for (i in 1:3) {
  r <- rec[rec$intensity == i, ]
  if (nrow(r)) cat("  intensity", i, ":", paste(sprintf("bin%d=%.4f", r$bin, r$value/mins_guess[r$bin]), collapse = "  "), "\n")
}
# Also solve: if MET = c(8,4,3.3), implied minutes
met_guess <- c(8, 4, 3.3)
cat("\nimplied minutes if MET = c(8,4,3.3):\n")
for (i in 1:3) {
  r <- rec[rec$intensity == i, ]
  if (nrow(r)) cat("  intensity", i, ":", paste(sprintf("bin%d=%.3f", r$bin, r$value/met_guess[i]), collapse = "  "), "\n")
}

cat("\n===== STEP 5: verify reconstruction against analysis table =====\n")
# Fit minutes per bin by least squares on ALL respondents with complete patterns
cmp <- j[!is.na(j$physical_activity) & !is.na(j$bin1) & !is.na(j$bin2) & !is.na(j$bin3), ]
met <- c(8, 4, 3.3)
# design: 12 columns = intensity x bin, coefficient = minutes*met
X <- matrix(0, nrow(cmp), 12)
for (i in 1:3) for (b in 1:4) {
  idx <- which(cmp[[paste0("bin", i)]] == b)
  X[idx, (i-1)*4 + b] <- cmp[[paste0("days", i)]][idx] * met[i]
}
fit <- lm.fit(X, cmp$physical_activity)
coef_min <- fit$coefficients / rep(met, each = 4)
cat("LS-implied minutes per day for each (intensity,bin):\n")
print(round(matrix(coef_min, nrow = 3, byrow = TRUE,
                   dimnames = list(c("vigorous","moderate","light"),
                                   c("<30min","30min-2h","2-4h",">=4h"))), 3))
pred <- as.vector(X %*% fit$coefficients)
cat("reconstruction R2:", 1 - sum((cmp$physical_activity - pred)^2) /
      sum((cmp$physical_activity - mean(cmp$physical_activity))^2), "\n")
cat("max abs error:", max(abs(cmp$physical_activity - pred)), "\n")
cat("exact matches (tol .01):", sum(abs(cmp$physical_activity - pred) < .01), "/", nrow(cmp), "\n")

out <- list(
  max_value = mx, n_ceiling = nrow(ceil),
  ceiling_patterns = unique(ceil[, c("bin1","days1","bin2","days2","bin3","days3")]),
  single_intensity_ratio = rec,
  ls_implied_minutes = matrix(coef_min, nrow = 3, byrow = TRUE,
                              dimnames = list(c("vigorous","moderate","light"),
                                              c("<30min","30min-2h","2-4h",">=4h"))),
  reconstruction_R2 = 1 - sum((cmp$physical_activity - pred)^2) /
    sum((cmp$physical_activity - mean(cmp$physical_activity))^2),
  reconstruction_maxabs_error = max(abs(cmp$physical_activity - pred))
)
write_json(out, file.path(DIR_OUT, "pa_reconstruction.json"), auto_unbox = TRUE, digits = 6, pretty = TRUE)
saveRDS(j, file.path(DIR_OUT, "stage2_joined.rds"))
cat("\nsaved: pa_reconstruction.json / stage2_joined.rds\n")
