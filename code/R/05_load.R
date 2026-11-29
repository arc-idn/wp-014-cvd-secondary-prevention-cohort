# Step 5. Load: builds the cohort and every estimate of the paper. Runs R/00_extract.R only when the five extracts in data/ are missing or
# ARC_REBUILD=1 is set (the raw claims are then read from the Dataverse through ARC_DATAVERSE, read only), then R/01_clean.R and R/02_tables.R.
# Reads data/_cohort_*.rds; writes the four workbooks outputs/TableC1 to TableC4 (through R/02_tables.R).

if (!USE_CACHE) source("R/00_extract.R", local = FALSE)
A <- local({
  source("R/01_clean.R", local = TRUE)
  source("R/02_tables.R", local = TRUE)
  A
})
