# Step 6. House look of the exhibits: the chart colours of the paper (the palette of the non-communicable diseases, taken by name from R/arc_style.R and
# R/shared_helpers_cvd.R), the chart theme with black x and y axes and no title (title, unit and source of each exhibit are written in its caption),
# English display labels, number formats, and the helper that writes the numbers behind every exhibit to outputs/tables/ (addXL). Reads the objects of
# R/05_load.R; writes nothing by itself.

th   <- function(b = 10) theme_arc(b)          # the chart theme is the ARC house theme (black axes, no grid)
fmt  <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")

# Chart colours: the series colours of the helper file (the centre palette of the house style). The scenarios of the simulation take four of them.
.lead <- arc_palette("NCD-E-01", "lead"); .tint <- arc_palette("NCD-E-01", "tint"); .acc <- arc_palette("NCD-E-01", "accent")
COL_SCEN <- c("Base Case" = ARC_FIX[["grey"]], "+10% Adherence" = .tint, "+20% Adherence" = ARC_FIX[["orange"]], "+50% Adherence" = .lead)
COL_SRC  <- c("FKTP" = .tint, "FKRTL_OP" = .lead)

# English display labels (the factor values of the data stay as they are, so that joins and colour keys match)
TYPE_LAB <- c("Acute MI" = "Acute myocardial infarction", "Acute Stroke" = "Acute stroke", "Heart Failure" = "Heart failure")
SCEN_LAB <- c("Base Case" = "Base case", "+10% Adherence" = "+10 points", "+20% Adherence" = "+20 points", "+50% Adherence" = "+50 points")
SRC_LAB  <- c("FKTP" = "Primary care (FKTP)", "FKRTL_OP" = "Hospital outpatient (FKRTL)")
relab <- function(x, map) { y <- map[as.character(x)]; unname(ifelse(is.na(y), as.character(x), unname(y))) }

# Labels of the terms of the models
TERM_LAB <- c("age" = "Age (per year)", "sexFemale" = "Female (against male)",
  "index_typeAcute Stroke" = "Acute stroke (against acute myocardial infarction)", "index_typeHeart Failure" = "Heart failure (against acute myocardial infarction)",
  "segmentPBI-APBD" = "PBI-APBD (against PBI-APBN)", "segmentPBPU" = "PBPU (against PBI-APBN)", "segmentPPU" = "PPU (against PBI-APBN)", "segmentBP" = "BP (against PBI-APBN)",
  "severityModerate" = "Moderate severity (against mild)", "severitySevere" = "Severe severity (against mild)",
  "islandSumatera" = "Sumatera (against Jawa)", "islandKalimantan" = "Kalimantan (against Jawa)", "islandSulawesi" = "Sulawesi (against Jawa)",
  "islandBali-NT" = "Bali-NT (against Jawa)", "islandMal-Papua" = "Mal-Papua (against Jawa)",
  "adherence_yr14-7" = "4 to 7 visits in the first year (against fewer than 4)", "adherence_yr18-12" = "8 to 12 visits in the first year (against fewer than 4)",
  "adherence_yr1>12" = "More than 12 visits in the first year (against fewer than 4)",
  "adherence_tv4-7" = "4 to 7 visits in the year (against fewer than 4)", "adherence_tv8-12" = "8 to 12 visits in the year (against fewer than 4)",
  "adherence_tv>12" = "More than 12 visits in the year (against fewer than 4)",
  "index_type" = "Type of event", "sex" = "Sex", "segment" = "Membership segment", "severity" = "Severity group", "island" = "Island",
  "adherence_yr1" = "Tier of visits, first year", "adherence_tv" = "Tier of visits, each year", "GLOBAL" = "Global test")
fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))

# A chart has no title, subtitle or source line of its own: the caption in the text carries all three
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

# Companion tables: every exhibit writes the numbers it shows to outputs/tables/<sheet>.csv and keeps them for the workbook (R/11_workbook.R)
XL <- list()
addXL <- function(name, df) {
  if (is.null(df) || !length(df)) return(invisible(df))
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df)
}
