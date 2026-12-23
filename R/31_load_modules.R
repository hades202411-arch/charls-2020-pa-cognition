# ==============================================================================
# 31_load_modules.R —— 从 10 个官方模块直接读取，合并到 DEM 19,395 锚
# 只读取分析需要的列；不做任何口径加工，仅保留原始编码
# ==============================================================================
source("./R/30_setup_fresh.R")
log_msg("\n================ 31. 读取原始模块 ================")

fs <- list.files(DIR_RAW, pattern = "\\.dta$", full.names = TRUE)
inv <- data.frame()
for (f in fs) {
  x <- read_dta(f, n_max = 1)
  n <- nrow(read_dta(f))
  inv <- rbind(inv, data.frame(module = basename(f), n_rows = n, n_cols = ncol(x),
                               has_ID = "ID" %in% names(x), stringsAsFactors = FALSE))
}
save_csv(inv, P3("01_module_sources.csv"))
print(inv)

# ---- 锚：人口学模块（2020 年全部受访者） ----
DEM_COLS <- c("ID","householdID","communityID","xrage","zrbirthyear","ba001","ba008",
              "ba009","ba010","zredu","ba011","proxy_2")
dem <- read_dta(file.path(DIR_RAW, "Demographic_Background.dta"), col_select = any_of(DEM_COLS))
dem$ID <- as.character(dem$ID)
log_msg("DEM: %d 行, 唯一 ID %d", nrow(dem), length(unique(dem$ID)))
stopifnot(nrow(dem) == 19395, length(unique(dem$ID)) == 19395)

# ---- 健康与功能模块 ----
HSF_COLS <- c("ID","proxy_5","da001",
              "da003_1_","da003_2_","da003_3_","da003_8_","da003_11_","da003_12_",
              "da002_1_","da002_2_","da002_3_","da002_8_","da002_11_","da002_12_",
              paste0("dc00",1:5), paste0("dc007_",1:5,"_1"), "dc009",
              paste0("dc012_s",1:10), paste0("dc028_s",1:10),
              paste0("dc0",16:25),
              "da030","da031",
              paste0("da032_",1:3,"_"), paste0("da033_",1:3,"_"),
              paste0("da034_",1:3,"_"), paste0("da035_",1:3,"_"), paste0("da036_",1:3,"_"),
              "da046","da047","da050_1","da050_2","da051","da052")
hsf <- read_dta(file.path(DIR_RAW, "Health_Status_and_Functioning.dta"),
                col_select = any_of(HSF_COLS))
hsf$ID <- as.character(hsf$ID)
log_msg("HSF: %d 行, 唯一 ID %d, 选入列 %d", nrow(hsf), length(unique(hsf$ID)), ncol(hsf))

# ---- 权重模块 ----
wt <- read_dta(file.path(DIR_RAW, "Weights.dta"), col_select = any_of(c("ID","INDV_weight_ad2","communityID")))
wt$ID <- as.character(wt$ID)
log_msg("Weights: %d 行, INDV_weight_ad2 非缺失 %d", nrow(wt), sum(!is.na(wt$INDV_weight_ad2)))

# ---- 以 DEM 为锚左连接 ----
d <- dem
i_h <- match(d$ID, hsf$ID); d$in_hsf <- as.integer(!is.na(i_h))
for (v in setdiff(names(hsf), "ID")) d[[v]] <- hsf[[v]][i_h]
i_w <- match(d$ID, wt$ID)
d$INDV_weight_ad2 <- wt$INDV_weight_ad2[i_w]
log_msg("匹配到 HSF: %d / %d  (未匹配 %d)", sum(d$in_hsf), nrow(d), sum(d$in_hsf == 0))
log_msg("匹配到 Weights: %d / %d", sum(!is.na(i_w)), nrow(d))

# 原始列去 labelled，保留数值
d <- as.data.frame(d)
for (v in names(d)) if (inherits(d[[v]], "haven_labelled")) d[[v]] <- as.numeric(d[[v]])

# ---- 结构清单 ----
st <- data.frame(variable = names(d),
                 class = vapply(d, function(x) class(x)[1], character(1)),
                 n_missing = vapply(d, function(x) sum(is.na(x)), integer(1)),
                 n_unique = vapply(d, function(x) length(unique(x[!is.na(x)])), integer(1)),
                 stringsAsFactors = FALSE)
st$pct_missing <- round(100 * st$n_missing / nrow(d), 2)
save_csv(st, P3("01_structure_overview.csv"))
log_msg("结构清单: %d 列", nrow(st))

saveRDS(d, P3("cohort_raw.rds"))
log_msg("保存 cohort_raw.rds (%d 行 x %d 列)", nrow(d), ncol(d))
