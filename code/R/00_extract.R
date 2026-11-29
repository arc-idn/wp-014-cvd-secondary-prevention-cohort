# ============================================================================================
# 00_extract.R  NCD-E-01  CVD secondary-prevention cohort: raw BPJS claims -> cohort extracts
#
# Reads the three BPJS Data Sampel (Reguler) files from the Dataverse, read-only, through ONE variable:
#   DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
# and writes five cohort-level extracts to data/ (CACHE_FILES, defined in the report setup):
#   _cohort_index_events.rds  first acute CVD inpatient admission per patient (the index cohort)
#   _cohort_readmissions.rds  later CVD admissions of the cohort
#   _cohort_fkrtl_op.rds      later CVD outpatient visits at hospitals
#   _cohort_member_status.rds mortality and enrolment status from MEMBER
#   _cohort_fktp_visits.rds   primary-care visits of the cohort
# The case definition (ICD-10 I21-I22, I50, I60-I64; first inpatient admission), the in-hospital death
# code and the severity mapping are decided here. Run it only to rebuild data/: the report skips it
# while all five files exist. To rebuild, delete them (or set ARC_REBUILD=1) and knit; needs about
# 30 GB of memory and a few minutes. Sourced from the report with local = TRUE (uses its objects).
# ============================================================================================

# ═══════════════════════════════════════════════════════════════════════════
# PHASE 1 - FKRTL: Index Cohort + Hospital Follow-up
# ═══════════════════════════════════════════════════════════════════════════
cat("### Phase 1: FKRTL (Hospital Claims)\n\n")
cat("Loading FKRTL...\n")
fkrtl_raw <- setDT(readRDS(file.path(BPJS_PATH, "MAIN BPJS FKRTL DATASET 2015-2024.rds")))
cat(format(nrow(fkrtl_raw), big.mark = ","), "rows loaded\n\n")

# ── FKL14 discharge status: identify death code BEFORE zap_labels ──────────
fkl14_map <- fkrtl_raw[!is.na(FKL14), .(
  label = unique(as.character(as_factor(FKL14)))
), by = .(value = as.integer(FKL14))][order(value)]
cat("FKL14 discharge status codes:\n\n")
print(fkl14_map)

death_codes_fkl14 <- fkl14_map[
  grepl("meninggal|mati|death|died", label, ignore.case = TRUE), value
]
cat("\nIn-hospital death code(s):", paste(death_codes_fkl14, collapse = ", "), "\n")
fkrtl_raw[, inhospital_death := as.integer(FKL14) %in% death_codes_fkl14]

# ── FKL17A rescue for 2015–2016 (100% NA) ────────────────────────────────
fkrtl_raw[
  is.na(FKL17A) | trimws(as.character(FKL17A)) == "",
  FKL17A := substr(trimws(as.character(as_factor(FKL17))), 1, 3)
]
fkrtl_raw <- zap_labels(fkrtl_raw)

# ── Primary diagnosis (3-digit ICD-10) ────────────────────────────────────
fkrtl_raw[, dx_primary := toupper(substr(trimws(as.character(FKL17A)), 1, 3))]
fkrtl_raw[dx_primary == "" | dx_primary == "NA", dx_primary := NA_character_]

# ── Filter to CVD ─────────────────────────────────────────────────────────
cvd_fkrtl <- fkrtl_raw[dx_primary %in% ALL_CVD_CODES]
n_cvd_fkrtl <- nrow(cvd_fkrtl)
cat("\nCVD encounters:", format(n_cvd_fkrtl, big.mark = ","), "\n")

# ── Derive variables ──────────────────────────────────────────────────────
cvd_fkrtl[, `:=`(
  adm_date  = as.IDate(FKL03),
  dis_date  = as.IDate(FKL04),
  dob       = as.IDate(PSTV03),
  year      = as.integer(year),
  weight    = as.numeric(PSTV15),
  claim_idr = as.numeric(FKL32),
  svc_type  = fcase(as.integer(FKL10) == 2L, "Inpatient",
                    as.integer(FKL10) == 1L, "Outpatient",
                    default = NA_character_),
  sex       = fcase(as.integer(PSTV05) == 1L, "Male",
                    as.integer(PSTV05) == 2L, "Female",
                    default = NA_character_),
  segment   = SEG_MAP[as.character(as.integer(FKL12))],
  prov_code = fifelse(as.integer(FKL05) == 99L, NA_character_,
                      as.character(as.integer(FKL05))),
  severity  = fcase(
    as.integer(FKL10) == 2L & as.integer(FKL23) == 2L, "Mild",
    as.integer(FKL10) == 2L & as.integer(FKL23) == 3L, "Moderate",
    as.integer(FKL10) == 2L & as.integer(FKL23) == 4L, "Severe",
    default = NA_character_
  ),
  index_type = fcase(
    dx_primary %in% c("I21", "I22"),        "Acute MI",
    dx_primary %in% paste0("I", 60:64),     "Acute Stroke",
    dx_primary == "I50",                     "Heart Failure",
    default = NA_character_
  )
)]

cvd_fkrtl[, `:=`(
  age       = floor(as.numeric(dis_date - dob) / 365.25),
  los       = fifelse(svc_type == "Inpatient",
                      pmax(as.numeric(dis_date - adm_date), 0, na.rm = TRUE), NA_real_),
  prov_name = PROV_LABELS[prov_code],
  island    = ISLAND_MAP[prov_code],
  age_group = make_age_group(floor(as.numeric(dis_date - dob) / 365.25))
)]

# ── INDEX COHORT: first acute CVD inpatient per patient ───────────────────
acute_ip <- cvd_fkrtl[svc_type == "Inpatient" & !is.na(index_type)]
setorder(acute_ip, PSTV01, adm_date)
index_events <- acute_ip[, .SD[1], by = PSTV01]

cat("\n**Index cohort:**", format(nrow(index_events), big.mark = ","), "patients\n\n")
print(index_events[, .N, by = index_type][order(-N)])
cat(sprintf("\nIn-hospital death at index: %s (%.1f%%)\n",
  format(sum(index_events$inhospital_death, na.rm = TRUE), big.mark = ","),
  mean(index_events$inhospital_death, na.rm = TRUE) * 100))

cohort_ids <- unique(index_events$PSTV01)

# ── Post-index FKRTL visits for cohort patients ──────────────────────────
cohort_fkrtl <- cvd_fkrtl[PSTV01 %in% cohort_ids]
cohort_fkrtl <- merge(cohort_fkrtl,
  index_events[, .(PSTV01, index_date = dis_date)],
  by = "PSTV01", all.x = TRUE)
post_index <- cohort_fkrtl[adm_date > index_date]

readmissions <- post_index[svc_type == "Inpatient"]
fkrtl_op     <- post_index[svc_type == "Outpatient"]

cat(sprintf("Post-index FKRTL: %s readmissions | %s OP visits\n",
  format(nrow(readmissions), big.mark = ","),
  format(nrow(fkrtl_op), big.mark = ",")))

# ── Save & free ──────────────────────────────────────────────────────────
saveRDS(index_events, CACHE_FILES["idx"])
saveRDS(readmissions[, .(PSTV01, adm_date, dis_date, dx_primary, index_type,
  cvd_group = fcase(
    dx_primary %in% CVD_GROUPS[["Hypertensive Disease"]],    "Hypertensive Disease",
    dx_primary %in% CVD_GROUPS[["Ischemic Heart Disease"]],  "Ischemic Heart Disease",
    dx_primary %in% CVD_GROUPS[["Heart Failure"]],           "Heart Failure",
    dx_primary %in% CVD_GROUPS[["Cerebrovascular Disease"]], "Cerebrovascular Disease",
    dx_primary %in% CVD_GROUPS[["Other Heart Disease"]],     "Other Heart Disease",
    dx_primary %in% CVD_GROUPS[["Peripheral Vascular"]],     "Peripheral Vascular"
  ),
  severity, los, claim_idr, inhospital_death, weight)], CACHE_FILES["readm"])
saveRDS(fkrtl_op[, .(PSTV01, adm_date, dx_primary, claim_idr, weight)],
  CACHE_FILES["fkrtl"])

rm(fkrtl_raw, cvd_fkrtl, acute_ip, cohort_fkrtl, post_index, readmissions, fkrtl_op)
invisible(gc())
cat("Phase 1 complete ✓\n\n")


# ═══════════════════════════════════════════════════════════════════════════
# PHASE 2 - MEMBER: Mortality & Enrollment Status
# ═══════════════════════════════════════════════════════════════════════════
cat("### Phase 2: MEMBER (Kepesertaan)\n\n")
cat("Loading MEMBER...\n")
member_raw <- setDT(readRDS(file.path(BPJS_PATH, "MAIN BPJS MEMBER DATASET 2015-2024.rds")))
cat(format(nrow(member_raw), big.mark = ","), "rows loaded\n")
member_raw <- zap_labels(member_raw)

cohort_member <- member_raw[PSTV01 %in% cohort_ids]
cat("Cohort members found:", format(n_distinct(cohort_member$PSTV01), big.mark = ","),
    "of", format(length(cohort_ids), big.mark = ","), "index patients\n")

# Per patient: ever died? death year? last observed year?
member_status <- cohort_member[, {
  s17 <- as.integer(PSTV17)
  s16 <- as.integer(PSTV16)
  s18 <- as.integer(PSTV18)
  is_dead <- (s17 == 2L) & !is.na(s17)
  .(
    ever_dead       = any(is_dead),
    death_year_mem  = if (any(is_dead)) min(s16[is_dead], na.rm = TRUE) else NA_integer_,
    death_year_pstv = if (any(!is.na(s18))) min(s18[!is.na(s18)]) else NA_integer_,
    last_member_yr  = max(s16, na.rm = TRUE),
    last_status     = s17[which.max(s16)]
  )
}, by = PSTV01]

# Use PSTV18 (exact death year) when available; otherwise fall back to status year
member_status[, death_year := fifelse(!is.na(death_year_pstv), death_year_pstv, death_year_mem)]

member_status[, final_status := fcase(
  ever_dead == TRUE,   "Dead",
  last_status == 1L,   "Active",
  default = "Inactive"
)]

cat("\nMember final status:\n")
print(member_status[, .N, by = final_status][order(-N)])

saveRDS(member_status, CACHE_FILES["mem"])
rm(member_raw, cohort_member); invisible(gc())
cat("Phase 2 complete ✓\n\n")


# ═══════════════════════════════════════════════════════════════════════════
# PHASE 3 - FKTP: Primary Care Follow-up
# ═══════════════════════════════════════════════════════════════════════════
cat("### Phase 3: FKTP (Primary Care)\n\n")
cat("Loading FKTP...\n")
fktp_raw <- setDT(readRDS(file.path(BPJS_PATH, "MAIN BPJS FKTP DATASET 2015-2024.rds")))
cat(format(nrow(fktp_raw), big.mark = ","), "rows loaded\n")
fktp_raw <- zap_labels(fktp_raw)

cohort_fktp <- fktp_raw[PSTV01 %in% cohort_ids]
cat("Cohort FKTP visits:", format(nrow(cohort_fktp), big.mark = ","), "\n")

# Detect visit date column
date_col <- intersect(c("date_kap", "FKP03"), names(cohort_fktp))[1]
cohort_fktp[, visit_date := as.IDate(get(date_col))]

# Detect diagnosis column
dx_col <- intersect(c("FKP14", "FKP15"), names(cohort_fktp))[1]
if (!is.null(dx_col)) {
  cohort_fktp[, dx_fktp := toupper(substr(trimws(as.character(get(dx_col))), 1, 3))]
} else {
  cohort_fktp[, dx_fktp := NA_character_]
}

saveRDS(cohort_fktp[!is.na(visit_date),
  .(PSTV01, visit_date, dx_fktp, weight = as.numeric(PSTV15))],
  CACHE_FILES["fktp"])

rm(fktp_raw, cohort_fktp); invisible(gc())
cat("Phase 3 complete ✓\n")

