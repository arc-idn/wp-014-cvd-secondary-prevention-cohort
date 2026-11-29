# Step 2. Every estimate and table of the paper, as the list A. Reads the objects of R/01_clean.R (cohort, cohort_surv, cohort_lm, annual_visits,
# all_followup, readmissions); writes the four workbooks outputs/TableC1 to TableC4 (the tables of the earlier editions) and nothing else.
# Sections: cohort flow and characteristics (Table C1), survival (Kaplan-Meier, landmark, Cox models), readmission, visit frequency and
# transitions, and the ten-year microsimulation. The statements are those of the earlier edition, in the same order; only the printing was
# replaced by data frames. Sourced with local = TRUE by R/05_load.R; the last line returns A.

A <- list()

# The four workbooks of the earlier editions are read by other reports by their labels, which carry an en dash between digits ("4-7" is "4\u20137" there).
# The workbooks keep those labels; the paper itself writes hyphens (the text dash rule), so the en dash is put back only when a workbook is written.
.xl_dash <- function(d) { d <- as.data.frame(d); d[] <- lapply(d, function(c) if (is.character(c) || is.factor(c)) gsub("(?<=[0-9])-(?=[0-9])", "\u2013", as.character(c), perl = TRUE) else c); d }

# ---- 1. Cohort flow ---------------------------------------------------------------------------------------------------------
# Derivation cascade: counts at each step, from the objects of R/01_clean.R.
A$flow <- data.table(
  Step = c("Index cohort: first acute cardiovascular inpatient admission of each patient",
           "Index patients found in the membership file",
           "Index patients with at least one later visit or admission"),
  N = c(nrow(cohort),
        sum(cohort$PSTV01 %in% member_status$PSTV01),
        sum(!is.na(cohort$last_visit_date)))
)

# ---- 2. Table C1: characteristics of the cohort by index event (gtsummary); writes outputs/TableC1_Cohort_Characteristics.xlsx ----
tbl_c1 <- cohort[, .(index_type, sex, age_group, segment, island, severity,
                      age, los, claim_idr, adherence_yr1,
                      event_death, readmitted)] |>
  as.data.frame() |>
  tbl_summary(
    by       = index_type,
    missing  = "no",
    label    = list(
      sex           ~ "Sex",
      age_group     ~ "Age Group",
      segment       ~ "JKN Segment",
      island        ~ "Island Region",
      severity      ~ "Index Severity",
      age           ~ "Age at Index (years)",
      los           ~ "Index LOS (days)",
      claim_idr     ~ "Index Claim (IDR)",
      adherence_yr1 ~ "First-Year Adherence",
      event_death   ~ "Died During Follow-up",
      readmitted    ~ "Readmitted (CVD)"
    ),
    statistic = list(
      all_categorical() ~ "{n} ({p}%)",
      all_continuous()  ~ "{median} ({p25}-{p75})"
    )
  ) |>
  add_overall() |>
  modify_header(label ~ "**Characteristic**") |>
  bold_labels()
t_c1 <- as.data.frame(tbl_c1$table_body[, c("label", "stat_0", "stat_1", "stat_2", "stat_3")])
names(t_c1) <- c("Characteristic", "Overall", names(PAL_INDEX))
write_xlsx(list(`TableC1_Cohort` = .xl_dash(t_c1)),
  path = file.path(OUT_PATH, "TableC1_Cohort_Characteristics.xlsx"))
A$c1 <- t_c1

# ---- 3. Severity validation: length of stay and cost by the casemix severity (FKL23: 2 mild, 3 moderate, 4 severe) -------------
sev_val <- cohort[!is.na(severity), .(
  n              = .N,
  mean_LOS       = round(mean(los, na.rm = TRUE), 1),
  median_LOS     = median(los, na.rm = TRUE),
  mean_cost_Rp_M = round(mean(claim_idr, na.rm = TRUE) / 1e6, 2),
  in_hosp_death  = round(mean(inhospital_death, na.rm = TRUE) * 100, 2),
  all_death_pct  = round(mean(event_death) * 100, 1)
), by = severity][order(match(as.character(severity), c("Mild","Moderate","Severe")))]
A$severity <- sev_val

# ---- 4. Survival: Kaplan-Meier overall and by index event (Figure C1) --------------------------------------------------------
# Helper: turns a survfit object into a tidy data frame for ggplot.
km_to_dt <- function(fit) {
  d <- data.table(
    time     = fit$time,
    surv     = fit$surv,
    lower    = fit$lower,
    upper    = fit$upper,
    n.risk   = fit$n.risk,
    n.event  = fit$n.event,
    n.censor = fit$n.censor
  )
  if (!is.null(fit$strata)) {
    d[, strata := rep(names(fit$strata), fit$strata)]
    d[, strata := gsub(".*=", "", strata)]
  } else {
    d[, strata := "Overall"]
  }
  t0 <- d[, .(time = 0, surv = 1, lower = 1, upper = 1,
              n.risk = NA_real_, n.event = 0, n.censor = 0), by = strata]
  d <- rbind(t0, d)
  setorder(d, strata, time)
  d
}
km_overall <- survfit(Surv(surv_yr, event_death) ~ 1, data = cohort)
km_type    <- survfit(Surv(surv_yr, event_death) ~ index_type, data = cohort)
A$dt_overall <- km_to_dt(km_overall)
A$dt_type    <- km_to_dt(km_type)

# Survival estimates at one, three and five years
surv_est <- summary(km_type, times = c(1, 3, 5))
A$surv_est <- data.table(
  type = gsub(".*=", "", surv_est$strata),
  year = surv_est$time,
  surv_pct = round(surv_est$surv * 100, 1),
  lower    = round(surv_est$lower * 100, 1),
  upper    = round(surv_est$upper * 100, 1)
)
s_all <- summary(km_overall, times = c(1, 3, 5))
A$surv_all <- data.table(year = s_all$time, surv = s_all$surv * 100, lower = s_all$lower * 100, upper = s_all$upper * 100)

# ---- 5. Survival by first-year visit tier, landmark at one year (Figure C2) ----------------------------------------------------
# Only patients alive at one year; the tier is classified from the visits of year 1 and the time origin is reset to one year after the index.
km_adh <- survfit(Surv(surv_yr_lm, event_death) ~ adherence_yr1, data = cohort_lm)
A$dt_adh <- km_to_dt(km_adh)
lr_test <- survdiff(Surv(surv_yr_lm, event_death) ~ adherence_yr1, data = cohort_lm)
A$logrank <- data.table(chisq = lr_test$chisq, df = length(lr_test$n) - 1,
                        p = 1 - pchisq(lr_test$chisq, length(lr_test$n) - 1))
A$landmark_n <- cohort_lm[, .N, by = adherence_yr1][order(adherence_yr1)]

# ---- 6. Cox proportional hazards on the landmark cohort, first-year tier fixed (Table C2, sheet a) ---------------------------
cox_data <- cohort_lm[!is.na(sex) & !is.na(segment)]
cox_mort <- coxph(
  Surv(surv_yr_lm, event_death) ~
    age + sex + index_type + segment + severity + island + adherence_yr1,
  data = cox_data
)
cox_s   <- summary(cox_mort)
cox_tbl <- data.table(
  term     = rownames(cox_s$coefficients),
  hr       = round(cox_s$conf.int[, "exp(coef)"], 3),
  hr_lower = round(cox_s$conf.int[, "lower .95"], 3),
  hr_upper = round(cox_s$conf.int[, "upper .95"], 3),
  p_value  = cox_s$coefficients[, "Pr(>|z|)"]
)
cox_tbl[, hr_ci := sprintf("%.2f (%.2f-%.2f)", hr, hr_lower, hr_upper)]
cox_tbl[, sig := fcase(p_value < 0.001, "***", p_value < 0.01, "**",
                       p_value < 0.05, "*", default = "")]
A$cox_fixed   <- cox_tbl
A$cox_fixed_n <- nrow(cox_data)

# ---- 7. Cox model with the visit tier of each follow-up year (Table C2, sheet b) ---------------------------------------------
# An annual person-period data set from the landmark: each row is one person-year, and the tier is the one of that year.
pp_list <- lapply(1:8, function(lm_yr) {
  data_fy <- lm_yr + 1  # maps landmark year to fu_year in annual_visits

  pp <- cohort_lm[surv_yr_lm > (lm_yr - 1), .(
    PSTV01, surv_yr_lm, event_death,
    age, sex, index_type, segment, severity, island
  )]

  yr_adh <- annual_visits[fu_year == data_fy, .(PSTV01, n_visits)]
  pp <- merge(pp, yr_adh, by = "PSTV01", all.x = TRUE)
  pp[is.na(n_visits), n_visits := 0L]
  pp[, adherence_tv := cut(n_visits, breaks = ADHERENCE_CUTS,
    labels = ADHERENCE_LABELS, right = FALSE)]

  pp[, `:=`(
    tstart = as.numeric(lm_yr - 1),
    tstop  = pmin(surv_yr_lm, as.numeric(lm_yr)),
    event  = event_death & surv_yr_lm > (lm_yr - 1) & surv_yr_lm <= lm_yr
  )]
  pp[tstop > tstart, .(PSTV01, tstart, tstop, event, adherence_tv,
    age, sex, index_type, segment, severity, island)]
})
person_period <- rbindlist(pp_list)
person_period[, `:=`(
  adherence_tv = factor(adherence_tv, levels = ADHERENCE_LABELS),
  index_type   = factor(index_type, levels = names(PAL_INDEX)),
  sex          = factor(sex, levels = c("Male", "Female")),
  segment      = factor(segment, levels = names(PAL_SEG)),
  severity     = factor(severity, levels = c("Mild", "Moderate", "Severe")),
  island       = factor(island, levels = names(PAL_ISLAND))
)]
A$pp_counts <- data.table(intervals = nrow(person_period), patients = dplyr::n_distinct(person_period$PSTV01),
                          events = sum(person_period$event))
cox_tv <- coxph(
  Surv(tstart, tstop, event) ~
    age + sex + index_type + segment + severity + island + adherence_tv,
  data = person_period[!is.na(sex) & !is.na(segment) & !is.na(adherence_tv)]
)
cox_tv_s   <- summary(cox_tv)
cox_tv_tbl <- data.table(
  term     = rownames(cox_tv_s$coefficients),
  hr       = round(cox_tv_s$conf.int[, "exp(coef)"], 3),
  hr_lower = round(cox_tv_s$conf.int[, "lower .95"], 3),
  hr_upper = round(cox_tv_s$conf.int[, "upper .95"], 3),
  p_value  = cox_tv_s$coefficients[, "Pr(>|z|)"]
)
cox_tv_tbl[, hr_ci := sprintf("%.2f (%.2f-%.2f)", hr, hr_lower, hr_upper)]
cox_tv_tbl[, sig := fcase(p_value < 0.001, "***", p_value < 0.01, "**",
                          p_value < 0.05, "*", default = "")]
A$cox_tv <- cox_tv_tbl
.tv_dat <- person_period[!is.na(sex) & !is.na(segment) & !is.na(adherence_tv)]
A$cox_tv_n <- nrow(.tv_dat)
A$tv <- list(rows = nrow(.tv_dat), patients = dplyr::n_distinct(.tv_dat$PSTV01), events = sum(.tv_dat$event))
A$compare_hr <- merge(
  cox_tbl[, .(term, `Fixed HR` = hr_ci)],
  cox_tv_tbl[, .(term, `TV HR` = hr_ci)],
  by = "term", all = TRUE
)[grepl("adherence|severity|index_type|sex", term, ignore.case = TRUE)]
write_xlsx(list(
  `TableC2a_Landmark_Fixed`  = .xl_dash(cox_tbl),
  `TableC2b_TimeVarying`     = .xl_dash(cox_tv_tbl)
), path = file.path(OUT_PATH, "TableC2_CoxPH_Mortality.xlsx"))

# ---- 8. Test of the proportional-hazards assumption (Schoenfeld residuals) -----------------------------------------------------
zph_fixed <- cox.zph(cox_mort); zph_tv <- cox.zph(cox_tv)
A$zph_fixed <- data.table(term = rownames(zph_fixed$table), chisq = zph_fixed$table[, "chisq"], df = zph_fixed$table[, "df"], p = zph_fixed$table[, "p"])
A$zph_tv    <- data.table(term = rownames(zph_tv$table), chisq = zph_tv$table[, "chisq"], df = zph_tv$table[, "df"], p = zph_tv$table[, "p"])

# ---- 9. Forest plot data (Figure C3): the time-varying model without the age term ------------------------------------------------
forest_dt <- copy(cox_tv_tbl[term != "age"])
forest_dt[, term_label := gsub("index_type|sex|segment|severity|island|adherence_tv", "", term)]
forest_dt[, term_label := trimws(term_label)]
setorder(forest_dt, hr)
forest_dt[, term_label := factor(term_label, levels = term_label)]
A$forest <- forest_dt

# ---- 10. Readmission: cumulative incidence of the first CVD readmission (Figure C4) -----------------------------------------------
km_readm_all  <- survfit(Surv(time_readm, event_readm) ~ 1, data = cohort_surv)
km_readm_type <- survfit(Surv(time_readm, event_readm) ~ index_type, data = cohort_surv)
A$dt_ra <- km_to_dt(km_readm_all)
A$dt_rt <- km_to_dt(km_readm_type)
readm_est <- summary(km_readm_type, times = c(1, 3, 5))
A$readm_est <- data.table(
  type = gsub(".*=", "", readm_est$strata),
  year = readm_est$time,
  readm_pct = round((1 - readm_est$surv) * 100, 1)
)

# ---- 11. Cox model for the first CVD readmission on the landmark cohort (Table C3) ----------------------------------------------
cox_readm <- coxph(
  Surv(time_readm_lm, event_readm_lm) ~
    age + sex + index_type + segment + severity + adherence_yr1,
  data = cohort_lm[!is.na(sex) & !is.na(segment)]
)
cox_r_s   <- summary(cox_readm)
cox_r_tbl <- data.table(
  term     = rownames(cox_r_s$coefficients),
  hr       = round(cox_r_s$conf.int[, "exp(coef)"], 3),
  hr_lower = round(cox_r_s$conf.int[, "lower .95"], 3),
  hr_upper = round(cox_r_s$conf.int[, "upper .95"], 3),
  p_value  = cox_r_s$coefficients[, "Pr(>|z|)"]
)
cox_r_tbl[, hr_ci := sprintf("%.2f (%.2f-%.2f)", hr, hr_lower, hr_upper)]
write_xlsx(list(
  `TableC3_CoxPH_Readm` = .xl_dash(cox_r_tbl)
), path = file.path(OUT_PATH, "TableC3_CoxPH_Readmission.xlsx"))
A$cox_readm <- cox_r_tbl
A$cox_readm_n <- nrow(cohort_lm[!is.na(sex) & !is.na(segment)])

# ---- 12. Visit frequency by follow-up year (Figure C5) and the transitions between tiers (Figure C6) -------------------------------
visit_trend <- all_followup[fu_year >= 1 & fu_year <= 9 &
  PSTV01 %in% cohort_surv$PSTV01, .(
  n_patients  = dplyr::n_distinct(PSTV01),
  mean_visits = .N / dplyr::n_distinct(PSTV01)
), by = .(fu_year, source)]
A$visit_trend <- visit_trend
adh_yr <- annual_visits[fu_year >= 1 & fu_year <= 9 &
  PSTV01 %in% cohort_surv$PSTV01]
adh_yr[, adherence := cut(n_visits, breaks = ADHERENCE_CUTS,
  labels = ADHERENCE_LABELS, right = FALSE)]
adh_yr_pct <- adh_yr[, .(n = .N), by = .(fu_year, adherence)]
adh_yr_pct[, pct := n / sum(n) * 100, by = fu_year]
A$adh_yr_pct <- adh_yr_pct
setorder(adh_yr, PSTV01, fu_year)
adh_yr[, next_adh := shift(adherence, type = "lead"), by = PSTV01]
adh_yr[, next_yr := shift(fu_year, type = "lead"), by = PSTV01]
adh_trans <- adh_yr[!is.na(next_adh) & next_yr == fu_year + 1,
  .(n = .N), by = .(from = adherence, to = next_adh)]
adh_trans[, pct := n / sum(n) * 100, by = from]
A$adh_trans <- adh_trans

# ---- 13. Inputs of the microsimulation: annual transition probabilities and mean costs from the observed person-years -----------------
# Complete person-year grid: every patient in every year alive, so that years without a visit count as the lowest tier.
py_base <- cohort_surv[, .(PSTV01, event_death, surv_yr, readmitted, time_readm)]
py_grid <- rbindlist(lapply(1:9, function(fy) {
  alive <- py_base[surv_yr > (fy - 1)]
  alive[, fu_year := fy]
  alive
}))
py <- merge(py_grid,
  adh_yr[, .(PSTV01, fu_year, n_visits, adherence)],
  by = c("PSTV01", "fu_year"), all.x = TRUE)
py[is.na(n_visits), n_visits := 0L]
py[is.na(adherence), adherence := cut(0L, breaks = ADHERENCE_CUTS,
  labels = ADHERENCE_LABELS, right = FALSE)]
A$py_counts <- data.table(complete_grid = nrow(py),
                          visits_only = nrow(adh_yr[fu_year >= 1 & fu_year <= 9 & PSTV01 %in% cohort_surv$PSTV01]))
py[, died_yr := event_death & surv_yr > (fu_year - 1) & surv_yr <= fu_year]
py[, readm_yr := readmitted & time_readm > (fu_year - 1) & time_readm <= fu_year]
tp <- py[, .(
  n_py       = .N,
  p_death    = mean(died_yr, na.rm = TRUE),
  p_readm    = mean(readm_yr, na.rm = TRUE)
), by = adherence]
A$tp <- tp[order(adherence)]
# Two states for the simulation: 8 or more visits (adherent) against fewer than 8
py[, adh_bin := fifelse(adherence %in% c("8-12", ">12"), "Adherent", "Non-adherent")]
py[, next_adh_bin := shift(adh_bin, type = "lead"), by = PSTV01]
py[, next_fy := shift(fu_year, type = "lead"), by = PSTV01]
adh_trans_bin <- py[!is.na(next_adh_bin) & next_fy == fu_year + 1,
  .(n = .N), by = .(from = adh_bin, to = next_adh_bin)]
adh_trans_bin[, pct := n / sum(n), by = from]
A$adh_trans_bin <- adh_trans_bin
tp_adh    <- py[adherence %in% c("8-12", ">12"), .(p_death = mean(died_yr, na.rm=TRUE), p_readm = mean(readm_yr, na.rm=TRUE))]
tp_nonadh <- py[!adherence %in% c("8-12", ">12"), .(
  p_death = mean(died_yr, na.rm = TRUE),
  p_readm = mean(readm_yr, na.rm = TRUE)
)]
params <- list(
  p_death_adh    = tp_adh$p_death,
  p_death_nonadh = tp_nonadh$p_death,
  p_readm_adh    = tp_adh$p_readm,
  p_readm_nonadh = tp_nonadh$p_readm,
  p_stay_adh     = adh_trans_bin[from == "Adherent" & to == "Adherent", pct],
  p_stay_nonadh  = adh_trans_bin[from == "Non-adherent" & to == "Non-adherent", pct],
  init_adh_pct   = cohort_lm[, mean(adherence_yr1 %in% c("8-12", ">12"))]   # initial share adherent: the landmark cohort, alive at one year
)
A$params <- params
# Mean costs used by the simulation: the mean claim of the index admission of adherent survivors (charged for each year an adherent patient is
# alive) and the mean claim of a readmission
cost_adh_annual  <- cohort_surv[adherence_yr1 %in% c("8-12", ">12") & !is.na(claim_idr),
  mean(claim_idr, na.rm = TRUE)]
cost_readm_event <- readmissions[, mean(claim_idr, na.rm = TRUE)]
A$costs <- list(cost_adh_annual = cost_adh_annual, cost_readm_event = cost_readm_event)

# ---- 14. The microsimulation engine: discrete-time state transitions for N_SIM simulated patients over N_CYCLES years ------------------
run_microsim <- function(n_sim, n_cycles, params, scenario_mod = list(),
                         cost_readm = 0, cost_annual_adh = 0) {
  p <- params
  if (!is.null(scenario_mod$adh_boost)) {
    p$init_adh_pct <- min(1, p$init_adh_pct + scenario_mod$adh_boost)
    p$p_stay_adh   <- min(1, p$p_stay_adh * (1 + scenario_mod$adh_boost))
    p$p_stay_nonadh <- max(0, p$p_stay_nonadh * (1 - scenario_mod$adh_boost))
  }
  adherent <- runif(n_sim) < p$init_adh_pct
  alive    <- rep(TRUE, n_sim)
  trace <- matrix(NA_real_, nrow = n_cycles + 1, ncol = 5,
    dimnames = list(NULL, c("alive", "alive_adh", "dead", "readm_yr", "cost")))
  trace[1, ] <- c(n_sim, sum(adherent), 0, 0, 0)
  cum_deaths <- 0L
  cum_readm  <- 0L
  cum_cost   <- 0
  for (t in seq_len(n_cycles)) {
    p_d <- ifelse(adherent, p$p_death_adh, p$p_death_nonadh)
    dies <- alive & (runif(n_sim) < p_d)
    alive[dies] <- FALSE
    cum_deaths <- cum_deaths + sum(dies)
    p_r <- ifelse(adherent, p$p_readm_adh, p$p_readm_nonadh)
    readm <- alive & (runif(n_sim) < p_r)
    n_readm_t <- sum(readm)
    cum_readm <- cum_readm + n_readm_t
    cycle_cost <- sum(alive & adherent) * cost_annual_adh +
                  n_readm_t * cost_readm
    cum_cost <- cum_cost + cycle_cost
    stays_adh <- alive & adherent & (runif(n_sim) < p$p_stay_adh)
    stays_nonadh <- alive & !adherent & (runif(n_sim) < p$p_stay_nonadh)
    new_adh <- alive
    new_adh[alive & adherent]  <- stays_adh[alive & adherent]
    new_adh[alive & !adherent] <- !stays_nonadh[alive & !adherent]
    adherent <- new_adh
    trace[t + 1, ] <- c(sum(alive), sum(alive & adherent),
                         cum_deaths, n_readm_t, cum_cost)
  }
  list(
    trace       = as.data.table(trace),
    alive_final = sum(alive),
    cum_deaths  = cum_deaths,
    cum_readm   = cum_readm,
    cum_cost    = cum_cost,
    survival_pct = sum(alive) / n_sim * 100
  )
}

# ---- 15. Scenarios (Table C4): N_ITER Monte Carlo iterations each, seed 2026 ----------------------------------------------------------
set.seed(2026)
scenarios <- list(
  "Base Case"        = list(adh_boost = 0),
  "+10% Adherence"   = list(adh_boost = 0.10),
  "+20% Adherence"   = list(adh_boost = 0.20),
  "+50% Adherence"   = list(adh_boost = 0.50)
)
sim_results <- lapply(names(scenarios), function(sc_name) {
  iters <- replicate(N_ITER, {
    res <- run_microsim(N_SIM, N_CYCLES, params,
      scenario_mod = scenarios[[sc_name]],
      cost_readm   = cost_readm_event,
      cost_annual_adh = cost_adh_annual)
    c(survival = res$survival_pct, deaths = res$cum_deaths,
      readm = res$cum_readm, cost = res$cum_cost)
  })
  data.table(
    scenario     = sc_name,
    survival_mean = mean(iters["survival", ]),
    survival_lo   = quantile(iters["survival", ], 0.025),
    survival_hi   = quantile(iters["survival", ], 0.975),
    deaths_mean   = mean(iters["deaths", ]),
    deaths_lo     = quantile(iters["deaths", ], 0.025),
    deaths_hi     = quantile(iters["deaths", ], 0.975),
    readm_mean    = mean(iters["readm", ]),
    readm_lo      = quantile(iters["readm", ], 0.025),
    readm_hi      = quantile(iters["readm", ], 0.975),
    cost_mean     = mean(iters["cost", ]),
    cost_lo       = quantile(iters["cost", ], 0.025),
    cost_hi       = quantile(iters["cost", ], 0.975)
  )
})
sim_summary <- rbindlist(sim_results)
sim_summary[, scenario := factor(scenario, levels = names(scenarios))]
base <- sim_summary[scenario == "Base Case"]
sim_summary[, `:=`(
  deaths_averted = base$deaths_mean - deaths_mean,
  readm_averted  = base$readm_mean - readm_mean,
  cost_diff_bn   = (cost_mean - base$cost_mean) / 1e9
)]
write_xlsx(list(`TableC4_Microsim` = as.data.frame(sim_summary)),
  path = file.path(OUT_PATH, "TableC4_Microsimulation.xlsx"))
A$sim_summary <- sim_summary
# One representative trace per scenario for Figure C7 (drawn after the iterations, as in the earlier editions, so the random numbers match)
traces <- lapply(names(scenarios), function(sc_name) {
  res <- run_microsim(N_SIM, N_CYCLES, params,
    scenario_mod = scenarios[[sc_name]],
    cost_readm = cost_readm_event,
    cost_annual_adh = cost_adh_annual)
  cbind(res$trace, year = 0:N_CYCLES, scenario = sc_name)
})
trace_dt <- rbindlist(traces)
trace_dt[, scenario := factor(scenario, levels = names(scenarios))]
A$trace <- trace_dt

# ---- 16. A few counts the text needs, from the same objects ----------------------------------------------------------------------------
A$counts <- list(
  n_cohort = nrow(cohort), n_surv_idx = nrow(cohort_surv), n_deaths = sum(cohort$event_death), n_readm = sum(cohort$readmitted),
  n_lm = nrow(cohort_lm), med_fu = median(cohort$surv_yr), q1_fu = unname(quantile(cohort$surv_yr, .25)), q3_fu = unname(quantile(cohort$surv_yr, .75)),
  inhosp = mean(cohort$inhospital_death, na.rm = TRUE) * 100, n_inhosp = sum(cohort$inhospital_death, na.rm = TRUE),
  n_lm_deaths = sum(cohort_lm$event_death), n_yr1_zero = sum(cohort$yr1_visits == 0), yr1_med = median(cohort$yr1_visits), yr1_mean = mean(cohort$yr1_visits),
  n_readm_rows = nrow(readmissions), n_readm_pat = dplyr::n_distinct(readmissions$PSTV01), n_op_rows = nrow(fkrtl_op), n_op_pat = dplyr::n_distinct(fkrtl_op$PSTV01),
  n_fktp_rows = nrow(fktp_visits), n_fktp_pat = dplyr::n_distinct(fktp_visits$PSTV01), n_member_rows = nrow(member_status)
)
A$cohort <- cohort                  # the patient table, kept for the data checks and the figures; never printed
A
