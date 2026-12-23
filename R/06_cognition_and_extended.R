# 06_cognition_and_extended.R —— 精确重建认知 0-31；全样本一致口径的放宽排除敏感性
source("./R/00_setup.R")

cat("===== A. exact cognition 0-31 reconstruction (editor #12) =====\n")
cc <- c("ID", paste0("dc00",1:5), paste0("dc007_",1:5),
        paste0("dc007_",1:5,"_1"), "dc009",
        paste0("dc012_s",1:10), paste0("dc013_s",1:10))
cog <- haven::read_dta(file.path(DIR_DATA,"CHARLS2020_Merged_Wide.dta"), col_select = any_of(cc))
cog$ID <- as.character(cog$ID)
ori <- rowSums(sapply(paste0("dc00",1:5), function(v) as.integer(as.numeric(cog[[v]])==1)), na.rm=TRUE)
# serial-7: correct successive subtractions 93,86,79,72,65
correct <- c(93,86,79,72,65)
s7 <- rep(0, nrow(cog))
for (i in 1:5) s7 <- s7 + as.integer(!is.na(cog[[paste0("dc007_",i,"_1")]]) &
                                     abs(as.numeric(cog[[paste0("dc007_",i,"_1")]]) - correct[i]) < .5)
numv <- function(x) suppressWarnings(as.numeric(as.character(x)))
draw <- as.integer(!is.na(numv(cog$dc009)) & numv(cog$dc009)==1)
imm <- rowSums(sapply(paste0("dc012_s",1:10), function(v) as.integer(!is.na(cog[[v]]) & as.numeric(cog[[v]])>0)), na.rm=TRUE)
del <- rowSums(sapply(paste0("dc013_s",1:10), function(v) as.integer(!is.na(cog[[v]]) & as.numeric(cog[[v]])>0)), na.rm=TRUE)
cog31 <- ori + s7 + draw + imm + del
cat("components mean: orientation",round(mean(ori),2)," serial7",round(mean(s7),2),
    " draw",round(mean(draw),2)," immediate",round(mean(imm),2)," delayed",round(mean(del),2),"\n")
cat("reconstructed 0-31: range",range(cog31)," mean",round(mean(cog31),2),"\n")
h <- openxlsx::read.xlsx(file.path(DIR_DATA,"health_data.xlsx")); h$ID <- as.character(h$ID)
chk <- merge(data.frame(ID=cog$ID, cog31=cog31), h[,c("ID","cognition_score","depression_score")], by="ID")
cat("paper cognition_score: range",range(chk$cognition_score)," mean",round(mean(chk$cognition_score),2),"\n")
cat("corr(reconstructed, paper) =",round(cor(chk$cog31, chk$cognition_score),4),
    " | exact agreement =",sum(chk$cog31==chk$cognition_score),"/",nrow(chk),"\n")
cat("mean abs diff =",round(mean(abs(chk$cog31-chk$cognition_score)),3),"\n")

cat("\n===== B. full-sample PA under IPAQ truncation (all 20,180) =====\n")
pa_cols <- c(paste0("da032_",1:3,"_"), paste0("da033_",1:3,"_"),
             paste0("da034_",1:3,"_"), paste0("da035_",1:3,"_"), paste0("da036_",1:3,"_"))
p <- haven::read_dta(file.path(DIR_DATA,"CHARLS2020_Merged_Wide.dta"),
                     col_select = any_of(c("ID",pa_cols)))
p$ID <- as.character(p$ID)
MINUTES <- c(15,45,180,240); MET <- c(8,4,3.3)
pa_ipaq <- rep(0, nrow(p)); pa_raw <- rep(0, nrow(p))
for (i in 1:3) {
  g <- p[[paste0("da032_",i,"_")]]; d34 <- p[[paste0("da034_",i,"_")]]
  d35 <- p[[paste0("da035_",i,"_")]]; d36 <- p[[paste0("da036_",i,"_")]]
  dd <- p[[paste0("da033_",i,"_")]]
  b <- rep(NA_integer_, nrow(p))
  b[g==1 & d34==1 & d35==1] <- 1; b[g==1 & d34==1 & d35==2] <- 2
  b[g==1 & d34==2 & d36==1] <- 3; b[g==1 & d34==2 & d36==2] <- 4
  b[g==2] <- 0
  ok <- !is.na(b) & b>0 & !is.na(dd)
  pa_raw[ok] <- pa_raw[ok] + MINUTES[b[ok]]*MET[i]*dd[ok]
  pa_ipaq[ok] <- pa_ipaq[ok] + pmin(MINUTES[b[ok]],180)*MET[i]*dd[ok]
}
P <- data.frame(ID=p$ID, pa_raw, pa_ipaq)
cat("full-sample pa_ipaq: mean",round(mean(pa_ipaq),1)," SD",round(sd(pa_ipaq),1),
    " max",max(pa_ipaq),"\n")

cat("\n===== C. relaxed-exclusion sensitivity WITH CONSISTENT EXPOSURE (editor #8) =====\n")
w <- readRDS(file.path(DIR_OUT,"wave5_clean.rds")); w$ID <- as.character(w$ID)
w <- merge(w, P, by="ID", all.x=TRUE)
nnum <- function(x) suppressWarnings(as.numeric(x))
w$cog <- nnum(w$cognition21); w$dep <- nnum(w$cesd30)
w$agri <- as.integer(nnum(w$hukou2)==1); w$male <- as.integer(nnum(w$gender)==1)
w$age_n <- nnum(w$age)
w$excl_stroke <- nnum(w$stroke)==1; w$excl_memory <- nnum(w$memory_disease)==1
z <- function(x) as.numeric(scale(x))
run <- function(keep, label) {
  s <- w[w$included | keep, ]
  s <- s[!is.na(s$cog) & !is.na(s$pa_ipaq) & !is.na(s$age_n), ]
  m <- lm(z(cog) ~ z(pa_ipaq) + z(age_n) + male + agri, data=s)
  cf <- summary(m)$coefficients
  cat(sprintf("  %-26s n=%5d  PA_ipaq beta=%.4f [%.4f,%.4f] p=%.3g\n", label, nobs(m),
      cf["z(pa_ipaq)","Estimate"],
      suppressMessages(confint(m))["z(pa_ipaq)",1], suppressMessages(confint(m))["z(pa_ipaq)",2],
      cf["z(pa_ipaq)","Pr(>|t|)"]))
  list(n=nobs(m), beta=cf["z(pa_ipaq)","Estimate"], p=cf["z(pa_ipaq)","Pr(>|t|)"])
}
r1 <- run(FALSE, "original analytic sample")
r2 <- run(w$excl_stroke, "retain stroke")
r3 <- run(w$excl_memory, "retain memory disease")
r4 <- run(w$excl_stroke | w$excl_memory, "retain both")
r5 <- run(rep(TRUE,nrow(w)), "no exclusions at all")

# merge into existing results JSON
RES <- jsonlite::fromJSON(file.path(DIR_OUT,"revision_B_results.json"), simplifyVector=FALSE)
RES$cognition_check <- list(range=c(min(cog31),max(cog31)), mean=mean(cog31),
  paper_range=range(chk$cognition_score), corr=cor(chk$cog31,chk$cognition_score),
  exact_agreement=sum(chk$cog31==chk$cognition_score), n=nrow(chk),
  components=list(orientation=mean(ori),serial7=mean(s7),draw=mean(draw),
                  immediate=mean(imm),delayed=mean(del)))
RES$relaxed_consistent <- list(original=r1, stroke=r2, memory=r3, both=r4, all=r5)
write_json(RES, file.path(DIR_OUT,"revision_B_results.json"), auto_unbox=TRUE, digits=6, pretty=TRUE)
cat("\nupdated revision_B_results.json\n")
