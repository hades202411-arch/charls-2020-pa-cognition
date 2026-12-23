# ==============================================================================
# 11_read_raw_modules.R —— 读取 10 个官方 .dta 模块，登记清单与勾稽关系
# ------------------------------------------------------------------------------
# 输入：./data/raw/*.dta  (CHARLS2020r 官方 2020 波原始数据副本)
# 输出：output/repro/module_inventory.csv, cohort_anchor.rds, raw_modules.rds
# ==============================================================================
source("./R/10_setup_repro.R")

log_msg("\n================ 11. 读取原始模块 ================")

# ---- 每个模块需要读取的列（只选论文变量相关的题，避免 403MB 合并版） ----
SEL <- list(
  Sample_Infor.dta = c("ID","householdID","communityID","died","crosssection","iyear","imonth","versionID"),
  Demographic_Background.dta = c("ID","householdID","communityID","proxy_2",
    "ba001","ba002","ba003_1","ba003_2","ba003_3","ba008","ba009","ba010","ba011",
    "xrage","xrgender","zrbirthyear","zredu","zrgender","xrpartner","xrtype"),
  Health_Status_and_Functioning.dta = c("ID","householdID","communityID","proxy","xrage",
    paste0("da003_",1:15,"_"), paste0("da002_",1:15,"_"),
    paste0("da032_",1:3,"_"), paste0("da033_",1:3,"_"), paste0("da034_",1:3,"_"),
    paste0("da035_",1:3,"_"), paste0("da036_",1:3,"_"), paste0("da037_",1:3,"_"),
    paste0("dc0",16:25), paste0("dc00",1:6),
    paste0("dc007_",1:5), paste0("dc007_",1:5,"_1"), "dc008","dc009",
    paste0("dc012_s",1:10), paste0("dc013_s",1:10),
    "da030","da031","da046","da047","da050_1","da050_2","da051","da052","da005","da006"),
  Weights.dta = c("ID","householdID","communityID","HH_weight","HH_weight_ad1","INDV_weight","INDV_weight_ad2"),
  Work_Retirement.dta = c("ID","householdID","communityID","fa001","fa004","fc001",
    "fb005","fb006","fb007","fc026","fc027"),
  COVID_Module.dta = c("ID","householdID","communityID","va001_s1","va003"),
  Individual_Income.dta = c("ID","householdID","communityID","ga001","ga002"),
  Exit_Module.dta = c("ID","householdID","communityID","exb001_1"),
  Family_Information.dta = c("householdID","communityID","ca001"),
  Household_Income.dta = c("householdID","communityID","gb001")
)

MOD <- list(); inv <- data.frame()
for (f in names(SEL)) {
  p <- file.path(DIR_RAW, f)
  # 只读存在的列；haven 的 col_select 支持 any_of
  d <- haven::read_dta(p, col_select = any_of(SEL[[f]]))
  if ("ID" %in% names(d)) d$ID <- as.character(d$ID)
  for (v in c("householdID","communityID")) if (v %in% names(d)) d[[v]] <- as.character(d[[v]])
  MOD[[f]] <- d
  inv <- rbind(inv, data.frame(
    module = f, n_rows = nrow(d), n_cols = ncol(d),
    key = if ("ID" %in% names(d)) "ID" else "householdID",
    n_unique_key = length(unique(d[[if ("ID" %in% names(d)) "ID" else "householdID"]])),
    has_individual_weight = "INDV_weight_ad2" %in% names(d),
    file_size_MB = round(file.size(p)/1024^2, 2), stringsAsFactors = FALSE))
  log_msg("  %-38s %6d 行 x %4d 列 | 键=%s 唯一=%d",
          f, nrow(d), ncol(d), if ("ID" %in% names(d)) "ID" else "householdID",
          length(unique(d[[if ("ID" %in% names(d)) "ID" else "householdID"]])))
}
write.csv(inv, file.path(DIR_OUT,"module_inventory.csv"), row.names=FALSE)

# ---- 勾稽：论文 2.1 的起点 19,395 ----
dem <- MOD[["Demographic_Background.dta"]]
si  <- MOD[["Sample_Infor.dta"]]
hsf <- MOD[["Health_Status_and_Functioning.dta"]]
chk <- data.frame(
  check = c("Sample_Infor 全样本框","Demographic_Background (论文起点 19,395)",
            "Health_Status_and_Functioning","Weights (横截面权重)","Exit_Module",
            "DEM 中 2020 横截面样本","DEM ID 全部在 Sample_Infor","HSF ID 全部在 DEM",
            "DEM 中未进入 HSF 的人数","health_data.xlsx 金标准 9,841"),
  value = c(nrow(si), nrow(dem), nrow(hsf), nrow(MOD[["Weights.dta"]]),
            nrow(MOD[["Exit_Module.dta"]]),
            sum(si$ID %in% dem$ID & si$iyear==2020 & si$crosssection==1),
            sum(dem$ID %in% si$ID), sum(hsf$ID %in% dem$ID),
            sum(!dem$ID %in% hsf$ID), length(GOLD)),
  stringsAsFactors = FALSE)
cat("\n---- 勾稽检查 ----\n"); print(chk, row.names=FALSE)
write.csv(chk, file.path(DIR_OUT,"cohort_reconciliation.csv"), row.names=FALSE)

# ---- 起点队列锚：DEM 的 19,395 人 ----
anchor <- dem[, c("ID","householdID","communityID")]
anchor$in_gold <- anchor$ID %in% GOLD
log_msg("\n起点队列 n=%d | 其中最终纳入论文分析 %d | 待排除 %d",
        nrow(anchor), sum(anchor$in_gold), sum(!anchor$in_gold))
saveRDS(anchor, file.path(DIR_OUT,"cohort_anchor.rds"))
saveRDS(MOD,    file.path(DIR_OUT,"raw_modules.rds"))
log_msg("保存: module_inventory.csv / cohort_reconciliation.csv / cohort_anchor.rds / raw_modules.rds")
