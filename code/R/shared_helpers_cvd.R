# ============================================================
# shared_helpers_cvd.R - CVD JKN Analysis Design System
# Project : cardiovascular secondary-prevention cohort under JKN, 2015-2024
# ============================================================

suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(scales)
  library(patchwork);  library(writexl)
  library(dplyr, warn.conflicts = FALSE)
})

# ── PATHS (all relative to the report folder analysis/, set by the report setup chunk) ──────
CVD_PATH  <- normalizePath(getwd(), mustWork = FALSE)     # the analysis/ folder
DATA_PATH <- file.path(CVD_PATH, "data")                  # cohort extracts (see R/00_extract.R)
OUT_PATH  <- file.path(CVD_PATH, "outputs")               # tables the knit writes
FIG_PATH  <- file.path(CVD_PATH, "outputs", "figures")    # figure files the knit writes (SVG + PNG)
# Dataverse is read-only and only used by R/00_extract.R (the one place raw claims are read).
DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
BPJS_PATH <- file.path(DATAVERSE, "3. Facility Based", "Data Sampel BPJS", "Nesting", "Reguler")

dir.create(OUT_PATH, showWarnings = FALSE)
dir.create(FIG_PATH, showWarnings = FALSE)

# ── ANALYSIS CONSTANTS ───────────────────────────────────────────────────────
ANALYSIS_YEARS <- 2015L:2024L
COVID_YEARS    <- c(2020L, 2021L)

# ── CVD ICD-10 DEFINITIONS ───────────────────────────────────────────────────
# Major cardiovascular disorders - excludes I80-I99 (venous/lymphatic/hemorrhoids)
CVD_GROUPS <- list(
  "Hypertensive Disease"     = paste0("I", 10:15),
  "Ischemic Heart Disease"   = paste0("I", 20:25),
  "Heart Failure"            = "I50",
  "Cerebrovascular Disease"  = paste0("I", 60:69),
  "Other Heart Disease"      = c(paste0("I", 26:49), paste0("I", 51:52)),
  "Peripheral Vascular"      = paste0("I", 70:79)
)
ALL_CVD_CODES <- unlist(CVD_GROUPS, use.names = FALSE)

# ── CVD ACUITY: Acute (index-eligible) vs Chronic/Sequelae ──────────────────
CVD_INDEX_CODES <- list(
  "Acute MI"      = c("I21", "I22"),
  "Acute Stroke"  = c("I60", "I61", "I62", "I63", "I64"),
  "Heart Failure"  = "I50"
)
CVD_INDEX_ALL <- unlist(CVD_INDEX_CODES, use.names = FALSE)

CVD_GROUP_LEVELS <- c(
  "Hypertensive Disease", "Ischemic Heart Disease", "Heart Failure",
  "Cerebrovascular Disease", "Other Heart Disease", "Peripheral Vascular"
)

# ── PROVINCE / ISLAND LABELS ─────────────────────────────────────────────────
PROV_LABELS <- c(
  "11"="Aceh","12"="Sumatera Utara","13"="Sumatera Barat","14"="Riau",
  "15"="Jambi","16"="Sumatera Selatan","17"="Bengkulu","18"="Lampung",
  "19"="Kep. Bangka Belitung","21"="Kep. Riau","31"="DKI Jakarta",
  "32"="Jawa Barat","33"="Jawa Tengah","34"="DI Yogyakarta",
  "35"="Jawa Timur","36"="Banten","51"="Bali","52"="NTB","53"="NTT",
  "61"="Kalimantan Barat","62"="Kalimantan Tengah","63"="Kalimantan Selatan",
  "64"="Kalimantan Timur","65"="Kalimantan Utara","71"="Sulawesi Utara",
  "72"="Sulawesi Tengah","73"="Sulawesi Selatan","74"="Sulawesi Tenggara",
  "75"="Gorontalo","76"="Sulawesi Barat","81"="Maluku","82"="Maluku Utara",
  "91"="Papua Barat","94"="Papua"
)

ISLAND_MAP <- c(
  "11"="Sumatera","12"="Sumatera","13"="Sumatera","14"="Sumatera","15"="Sumatera",
  "16"="Sumatera","17"="Sumatera","18"="Sumatera","19"="Sumatera","21"="Sumatera",
  "31"="Jawa","32"="Jawa","33"="Jawa","34"="Jawa","35"="Jawa","36"="Jawa",
  "51"="Bali-NT","52"="Bali-NT","53"="Bali-NT",
  "61"="Kalimantan","62"="Kalimantan","63"="Kalimantan","64"="Kalimantan","65"="Kalimantan",
  "71"="Sulawesi","72"="Sulawesi","73"="Sulawesi","74"="Sulawesi","75"="Sulawesi","76"="Sulawesi",
  "81"="Mal-Papua","82"="Mal-Papua","91"="Mal-Papua","94"="Mal-Papua"
)

SEG_MAP <- c(
  "1"="PBI-APBN","2"="PBI-APBD","3"="PBPU","4"="PPU","5"="BP"
)

# ── COLOUR PALETTES (mapped to the ARC flagship palette in arc_style.R; NCD is a navy centre) ─────
.NAV <- "#1E3A5F"; .BLU <- "#5f8fbf"; .LBL <- "#a9c3dc"; .RUS <- "#c06a3d"; .DEP <- "#8f3b17"; .GLD <- "#C9A04F"; .INK <- "#1D2B36"; .MUT <- "#6b7280"
PAL_CVD <- c(
  "Hypertensive Disease"    = .BLU,
  "Ischemic Heart Disease"  = .DEP,
  "Heart Failure"           = .RUS,
  "Cerebrovascular Disease" = .NAV,
  "Other Heart Disease"     = .GLD,
  "Peripheral Vascular"     = .MUT
)
PAL_SEX    <- c("Male" = .NAV, "Female" = .RUS)
PAL_SEG    <- c("PBI-APBN"=.DEP,"PBI-APBD"=.RUS,"PBPU"=.GLD,
                "PPU"=.BLU,"BP"=.NAV)
PAL_ISLAND <- c("Jawa"=.NAV,"Sumatera"=.BLU,"Kalimantan"=.GLD,
                "Sulawesi"=.RUS,"Bali-NT"=.DEP,"Mal-Papua"=.MUT)
PAL_TYPE   <- c("Inpatient"=.RUS,"Outpatient"=.NAV)
PAL_INDEX  <- c("Acute MI"=.DEP,"Acute Stroke"=.NAV,"Heart Failure"=.GLD)
PAL_ADHERE <- c("<4"=.DEP,"4-7"=.RUS,"8-12"=.BLU,">12"=.NAV)
PAL_STATE  <- c("Alive (Adherent)"=.NAV,"Alive (Non-adherent)"=.RUS,
                "Readmitted"=.GLD,"Dead"=.INK)

# ── MASTER THEME: the report's theme_pph() now draws the ARC house chart theme (R/arc_style.R) ──
# Same arguments as before; grid and strip arguments are ignored (house style: black axes, no grid).
theme_pph <- function(base = 13, legend_pos = "bottom", grid = "h", strip_bold = TRUE) {
  theme_arc(10) + theme(legend.position = legend_pos)
}

# ── SAVE HELPER ───────────────────────────────────────────────────────────────
save_fig <- function(p, name, w = 16, h = 10) {
  ggsave(file.path(FIG_PATH, paste0(name, ".svg")),
         plot = p, width = w, height = h, units = "in")
  ggsave(file.path(FIG_PATH, paste0(name, ".png")),
         plot = p, width = w, height = h, units = "in", dpi = 200, bg = "white")
  message("Saved: ", name, " (", w, "×", h, "in)")
  invisible(p)
}

# ── ICD NORMALIZER ────────────────────────────────────────────────────────────
norm_icd3 <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- gsub("\\.", "", x)
  substr(x, 1, 3)
}

# ── AGE GROUPING ──────────────────────────────────────────────────────────────
make_age_group <- function(age) {
  cut(age,
    breaks = c(-Inf, 18, 35, 45, 55, 65, Inf),
    labels = c("<18", "18-34", "35-44", "45-54", "55-64", "65+"),
    right  = FALSE, include.lowest = TRUE
  )
}

