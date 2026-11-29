# Step 4. Setup shared by the whole paper: packages, folders, options, the ARC chart and table style and the constants of the cohort.
# Sourced first by the paper (cvd_cohort_analysis.qmd). All paths are relative to the analysis folder (Quarto and RStudio run the chunks
# of a document in the folder of the document). Reads R/arc_style.R and R/shared_helpers_cvd.R; writes nothing except the empty output folders.

# ---- packages: stop with the install call if one is missing ---------------------------------------------------------
.pkgs <- c("data.table", "dplyr", "ggplot2", "scales", "patchwork", "writexl", "survival", "gtsummary", "haven", "knitr", "svglite", "ggrepel")
.miss <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss)) stop("Install first: install.packages(c(", toString(dQuote(.miss, FALSE)), "))")
suppressPackageStartupMessages({ library(survival); library(gtsummary); library(haven) })

# ---- options and folders ------------------------------------------------------------------------------------------------
options(scipen = 999, OutDec = ".", knitr.kable.NA = "-")
OUT_DIR <- "outputs"                              # tables (csv), the workbook and the register of numbers
dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)
if (!dir.exists("data")) stop("Missing the folder data/ next to this file (see README.md).")

# ---- ARC house style: theme_arc() for charts, centre palette by name, figures drawn at the width they are shown -----------
source("R/arc_style.R")
arc_fig_width(9)

# ---- helpers of the cohort (ICD groups, palettes, theme, file locations) --------------------------------------------------
source("R/shared_helpers_cvd.R")

# ---- cohort constants -------------------------------------------------------------------------------------------------
STUDY_END <- as.IDate("2024-12-31")             # end of the claims data
ADHERENCE_CUTS   <- c(-Inf, 4, 8, 13, Inf)      # outpatient visits in a follow-up year: <4, 4-7, 8-12, >12 (observed mean about 7.5 a year)
ADHERENCE_LABELS <- c("<4", "4-7", "8-12", ">12")
N_SIM    <- 10000L                              # simulated patients
N_CYCLES <- 10L                                 # years simulated
N_ITER   <- 200L                                # Monte Carlo iterations for the interval

# ---- the five cohort extracts of data/ (made once from the raw claims by R/00_extract.R) ----------------------------------
CACHE_FILES <- c(
  idx   = file.path(DATA_PATH, "_cohort_index_events.rds"),
  readm = file.path(DATA_PATH, "_cohort_readmissions.rds"),
  fkrtl = file.path(DATA_PATH, "_cohort_fkrtl_op.rds"),
  mem   = file.path(DATA_PATH, "_cohort_member_status.rds"),
  fktp  = file.path(DATA_PATH, "_cohort_fktp_visits.rds")
)
USE_CACHE <- all(file.exists(CACHE_FILES)) && Sys.getenv("ARC_REBUILD") != "1"
