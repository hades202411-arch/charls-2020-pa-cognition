# CHARLS 2020 大修重分析 —— RStudio 项目初始化
# 在 RStudio 中打开 CHARLS_Revision.Rproj 后，先 source 本文件
options(stringsAsFactors = FALSE, scipen = 6)
ROOT <- "."
DIR_DATA <- file.path(ROOT, "data"); DIR_OUT <- file.path(ROOT, "output")
DIR_R <- file.path(ROOT, "R");      DIR_DOC <- file.path(ROOT, "docs")
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(data.table); library(jsonlite)
  library(survey); library(sandwich); library(lmtest); library(boot); library(splines)
})
cat("R:", R.version.string, "| libPaths:", .libPaths()[1], "\n")
