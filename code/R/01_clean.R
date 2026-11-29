# Step 1. Cohort assembly. Reads the five extracts in data/ (through the paths set in R/04_setup.R), joins the membership file (death, last
# year enrolled), the later hospital admissions and the follow-up visits, and derives for each patient the survival time, the event flags, the
# first-year visit tier and the one-year landmark cohort. Creates cohort, cohort_surv, cohort_lm, annual_visits, all_followup, readmissions,
# fkrtl_op, fktp_visits and member_status; writes nothing. Sourced with local = TRUE by R/05_load.R.
# ── Load intermediates ────────────────────────────────────────────────────────
index_events  <- readRDS(CACHE_FILES["idx"])
readmissions  <- readRDS(CACHE_FILES["readm"])
fkrtl_op      <- readRDS(CACHE_FILES["fkrtl"])
member_status <- readRDS(CACHE_FILES["mem"])
fktp_visits   <- readRDS(CACHE_FILES["fktp"])

# ── Re-derive severity from raw FKL23 (cached data may have old mapping) ──────
# FKL23 for inpatient: 2=Severity I (Mild), 3=Severity II (Moderate), 4=Severity III (Severe)
# FKL23=1 is outpatient label, FKL23=9 is unspecified
index_events[, severity := fcase(
  as.integer(FKL23) == 2L, "Mild",
  as.integer(FKL23) == 3L, "Moderate",
  as.integer(FKL23) == 4L, "Severe",
  default = NA_character_
)]

# ── Base cohort: index events ─────────────────────────────────────────────────
cohort <- index_events[, .(
  PSTV01, index_date = dis_date, index_adm = adm_date,
  index_type, dx_primary, age, sex, segment, severity,
  prov_code, prov_name, island, age_group, los, claim_idr,
  weight, inhospital_death, year
)]
# Age-group labels of the extract carry an en dash; the paper writes a hyphen (labels only, same groups)
cohort[, age_group := factor(gsub("\u2013", "-", as.character(age_group)), levels = gsub("\u2013", "-", levels(age_group)))]

# ── Merge mortality from MEMBER ───────────────────────────────────────────────
cohort <- merge(cohort, member_status[, .(PSTV01, ever_dead, death_year,
  last_member_yr, final_status)], by = "PSTV01", all.x = TRUE)

# Patients not found in MEMBER → treat as censored
cohort[is.na(final_status), `:=`(ever_dead = FALSE, final_status = "Active")]
cohort[is.na(last_member_yr), last_member_yr := year(STUDY_END)]

# ── First readmission per patient ─────────────────────────────────────────────
setorder(readmissions, PSTV01, adm_date)
first_readm <- readmissions[, .SD[1], by = PSTV01]
cohort <- merge(cohort,
  first_readm[, .(PSTV01, readm_date = adm_date, readm_dx = dx_primary,
                   readm_death = inhospital_death, readm_los = los, readm_cost = claim_idr)],
  by = "PSTV01", all.x = TRUE)
cohort[, readmitted := !is.na(readm_date)]

# ── Follow-up visits: combine FKRTL OP + FKTP ────────────────────────────────
all_followup <- rbind(
  fkrtl_op[, .(PSTV01, visit_date = adm_date, source = "FKRTL_OP")],
  fktp_visits[, .(PSTV01, visit_date, source = "FKTP")]
)
all_followup <- merge(all_followup,
  cohort[, .(PSTV01, index_date)], by = "PSTV01")
all_followup <- all_followup[visit_date > index_date]
all_followup[, `:=`(
  days_post = as.numeric(visit_date - index_date),
  fu_year   = pmax(1L, ceiling(as.numeric(visit_date - index_date) / 365.25))
)]

# Annual visit counts per patient
annual_visits <- all_followup[fu_year >= 1 & fu_year <= 10,
  .(n_visits = .N, n_fktp = sum(source == "FKTP"), n_fkrtl_op = sum(source == "FKRTL_OP")),
  by = .(PSTV01, fu_year)]

# Last known visit date per patient (for refining censoring)
last_visit <- all_followup[, .(last_visit_date = max(visit_date)), by = PSTV01]
cohort <- merge(cohort, last_visit, by = "PSTV01", all.x = TRUE)

# First-year adherence (primary adherence measure)
yr1 <- annual_visits[fu_year == 1, .(PSTV01, yr1_visits = n_visits)]
cohort <- merge(cohort, yr1, by = "PSTV01", all.x = TRUE)
cohort[is.na(yr1_visits), yr1_visits := 0L]
cohort[, adherence_yr1 := cut(yr1_visits, breaks = ADHERENCE_CUTS,
  labels = ADHERENCE_LABELS, right = FALSE)]

# ── Survival time & event definitions ─────────────────────────────────────────
# Priority: in-hospital death > MEMBER death > censored

cohort[, `:=`(event_death = FALSE, end_date = as.IDate(NA))]

# 1) In-hospital death at index
cohort[inhospital_death == TRUE, `:=`(event_death = TRUE, end_date = index_date)]

# 2) In-hospital death at readmission
cohort[event_death == FALSE & readm_death == TRUE, `:=`(
  event_death = TRUE, end_date = readm_date)]

# 3) Out-of-hospital death (from MEMBER)
cohort[event_death == FALSE & ever_dead == TRUE, `:=`(
  event_death = TRUE,
  end_date    = as.IDate(paste0(death_year, "-07-01"))  # mid-year approximation
)]

# 4) Censoring
cohort[event_death == FALSE, end_date := fcase(
  final_status == "Inactive", as.IDate(paste0(last_member_yr, "-12-31")),
  default = STUDY_END
)]

# Refine: if last visit is after end_date for censored patients, use last visit
cohort[event_death == FALSE & !is.na(last_visit_date) & last_visit_date > end_date,
  end_date := pmin(last_visit_date, STUDY_END)]

cohort[, `:=`(
  surv_days = pmax(as.numeric(end_date - index_date), 0),
  surv_yr   = pmax(as.numeric(end_date - index_date), 0) / 365.25
)]

# ── Readmission time ─────────────────────────────────────────────────────────
cohort[, `:=`(
  event_readm = readmitted,
  time_readm  = fifelse(readmitted,
    pmax(as.numeric(readm_date - index_date), 0),
    surv_days) / 365.25
)]

# ── Factor ordering ──────────────────────────────────────────────────────────
cohort[, `:=`(
  index_type   = factor(index_type, levels = names(PAL_INDEX)),
  sex          = factor(sex, levels = c("Male", "Female")),
  segment      = factor(segment, levels = names(PAL_SEG)),
  severity     = factor(severity, levels = c("Mild", "Moderate", "Severe")),
  island       = factor(island, levels = names(PAL_ISLAND)),
  adherence_yr1 = factor(adherence_yr1, levels = ADHERENCE_LABELS)
)]

# ── Exclude index deaths from adherence-dependent analyses ────────────────────
cohort_surv <- cohort[inhospital_death == FALSE]  # survived index

# ── LANDMARK COHORT at 1 year ────────────────────────────────────────────────
# Fixes survival bias: patients who die early have few visits NOT because of
# non-adherence but because they're dead. Landmark restricts to patients
# ALIVE at 1 year, classifies adherence from year-1 visits, then measures
# survival from the 1-year mark onwards.
cohort_lm <- cohort_surv[surv_yr > 1 & !is.na(adherence_yr1)]
cohort_lm[, `:=`(
  surv_yr_lm   = surv_yr - 1,
  surv_days_lm = surv_days - 365L,
  time_readm_lm = pmax(time_readm - 1, 0),
  # Re-classify readmission: only post-landmark readmissions count
  event_readm_lm = readmitted & time_readm > 1
)]

