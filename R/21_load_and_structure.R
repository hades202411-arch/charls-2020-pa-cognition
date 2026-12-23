# ==============================================================================
# 21_load_and_structure.R —— S1 数据导入与结构检查 / 初始化格式.csv (UTF-8)
# ==============================================================================
source("./R/20_init_contract.R")
log_msg("\n================ S1 数据导入与结构检查 ================")

t0 <- Sys.time()
meta <- read_dta(P_WIDE, n_max = 0)
ALL <- names(meta)
LBL <- vapply(meta, function(x) { l <- attr(x, "label"); if (is.null(l)) "" else as.character(l)[1] }, character(1))
TYP <- vapply(meta, function(x) paste(class(x)[1], typeof(x), sep = "/"), character(1))
log_msg("宽表元数据: %d 列 (n_max=0, 不载入数据)", length(ALL))

# ---- 需要载入的列（按 13/18 脚本已验证的变量重建规则） ----
SEL <- c(
  "ID","householdID","communityID","versionID",
  paste0("_src_", c("SAMP","DEM","HSF","WORK","INDINC","COVID","EXIT","WGT","FAM","HHINC")),
  "iyear","imonth","xrage","xrage_HSF","xrtype_HSF",
  "ba001","ba008","ba009","ba010","ba011","zredu",
  paste0("da002_", 1:3, "_"),
  paste0("da003_", c(1,2,3,8,11,12), "_"),
  paste0("dc00", 1:5), paste0("dc007_", 1:5, "_1"), "dc009",
  paste0("dc012_s", 1:13), paste0("dc013_s", 1:12),
  paste0("dc014_s", 1:12), paste0("dc028_s", 1:12),
  paste0("dc0", 16:25),
  "da030","da031","da046","da047","da050_1","da050_2","da051","da052",
  as.vector(outer(c("da032","da033","da034","da035","da036"), 1:3,
                  function(a,b) paste0(a,"_",b,"_"))),
  "INDV_weight_ad2","INDV_weight","HH_weight")
SEL <- unique(SEL)
missing_cols <- setdiff(SEL, ALL)
SEL <- intersect(SEL, ALL)
log_msg("请求列 %d | 实际载入 %d | 缺失 %d", length(SEL)+length(missing_cols), length(SEL), length(missing_cols))
if (length(missing_cols)) log_msg("  缺失列: %s", paste(missing_cols, collapse=", "))

w <- as.data.frame(read_dta(P_WIDE, col_select = SEL))
w$ID <- as.character(w$ID)
w$householdID <- as.character(w$householdID)
w$communityID <- as.character(w$communityID)
log_msg("宽表载入: %d 行 x %d 列 | 唯一 ID %d | 耗时 %.1fs",
        nrow(w), ncol(w), length(unique(w$ID)),
        as.numeric(difftime(Sys.time(), t0, units = "secs")))

# ---- DEM 锚 ----
dem <- read_dta(P_DEM, col_select = "ID")
dem$ID <- as.character(dem$ID)
anchor <- dem$ID
log_msg("DEM 锚: %d 人 (唯一 %d)", length(anchor), length(unique(anchor)))
cat("宽表 ID 在 DEM 内:", sum(w$ID %in% anchor),
    "| 不在:", sum(!w$ID %in% anchor),
    "| _src_DEM=1:", sum(TF(num(w$`_src_DEM`) == 1)), "\n")

d <- w[w$ID %in% anchor, , drop = FALSE]
stopifnot(nrow(d) == 19395, length(unique(d$ID)) == 19395)
log_msg("以 DEM 锚初始化清洗队列: %d 行 x %d 列", nrow(d), ncol(d))

# ---- 01_init_format.csv (UTF-8，全 4,213 列格式清单) ----
src <- ifelse(grepl("^_src_", ALL), "merge indicator",
       ifelse(grepl("^(ba|xr|zr)", ALL), "DEM / harmonized",
       ifelse(grepl("^dc", ALL), "HSF cognition & CES-D",
       ifelse(grepl("^da", ALL), "HSF health & behaviour",
       ifelse(grepl("weight$", ALL, ignore.case=TRUE), "weights", "other module")))))
fmt <- data.frame(
  column = ALL,
  r_class_type = TYP,
  stata_label = LBL,
  module_group = src,
  selected_for_cleaning = as.integer(ALL %in% SEL),
  role = ifelse(ALL %in% c("ID","householdID","communityID"), "key",
         ifelse(grepl("^_src_", ALL), "source flag",
         ifelse(ALL %in% SEL, "raw item / analytic source", "not used"))),
  stringsAsFactors = FALSE)
save_csv(fmt, P("01_init_format.csv"))
log_msg("写出 01_init_format.csv (UTF-8): %d 行", nrow(fmt))

# ---- 结构清单（载入列的取值概况） ----
overview <- data.frame()
for (v in SEL) {
  x <- d[[v]]
  xn <- num(x)
  overview <- rbind(overview, data.frame(
    column = v, class = class(x)[1], label = LBL[[v]],
    n_nonmissing = sum(!is.na(x)), n_missing = sum(is.na(x)),
    pct_missing = round(100*mean(is.na(x)),2),
    n_unique = length(unique(x[!is.na(x)])),
    min = if (all(is.na(xn))) NA else round(min(xn, na.rm=TRUE),2),
    max = if (all(is.na(xn))) NA else round(max(xn, na.rm=TRUE),2),
    example = paste(head(as.character(x[!is.na(x)]),3), collapse=" | "),
    stringsAsFactors = FALSE))
}
save_csv(overview, P("01_structure_overview.csv"))

# ---- 模块来源覆盖 ----
srcs <- grep("^_src_", names(d), value=TRUE)
mc <- data.frame(module = srcs,
  n_present = as.integer(sapply(srcs, function(v) sum(TF(num(d[[v]]) == 1)))),
  stringsAsFactors = FALSE)
mc$pct <- round(100*mc$n_present/nrow(d),2)
save_csv(mc, P("01_module_coverage.csv"))
print(mc, row.names=FALSE)

# ---- 冻结原始快照（只读，后续所有步骤从此出发） ----
saveRDS(d, P("cohort_wide_raw.rds"))
log_msg("冻结原始快照 cohort_wide_raw.rds | S1 完成，耗时 %.1fs",
        as.numeric(difftime(Sys.time(), t0, units = "secs")))
