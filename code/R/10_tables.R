# Step 10. Tables of the paper, built from the list of estimates A (R/02_tables.R) as display data frames with English labels and one
# decimal convention; each writes the numbers it shows to outputs/tables/<sheet>.csv (addXL). Reads A; writes nothing else.

ci   <- function(x, lo, hi, d = 2) sprintf(paste0("%.", d, "f (%.", d, "f to %.", d, "f)"), x, lo, hi)
ci1  <- function(x, lo, hi) sprintf("%.1f (%.1f to %.1f)", x, lo, hi)

# Cohort flow
T_FLOW <- data.frame(Step = A$flow$Step, Patients = fmt(A$flow$N), check.names = FALSE); addXL("cohort_flow", A$flow)

# Table C1: characteristics by type of event. Rows without a value are the names of the groups (bold).
.c1 <- A$c1
.lab <- c(Sex = "Sex", "Age Group" = "Age group", "JKN Segment" = "Membership segment", "Island Region" = "Island",
  "Index Severity" = "Severity group of the first admission", "Age at Index (years)" = "Age at discharge (years)", "Index LOS (days)" = "Length of stay (days)",
  "Index Claim (IDR)" = "Claim of the first admission (IDR)", "First-Year Adherence" = "Visits in the first year", "Died During Follow-up" = "Died during follow-up",
  "Readmitted (CVD)" = "Readmitted with a cardiovascular diagnosis")
.c1$Characteristic <- ifelse(.c1$Characteristic %in% names(.lab), .lab[.c1$Characteristic], .c1$Characteristic)
.hdr <- is.na(.c1$Overall)
.c1$Characteristic[.hdr] <- paste0("**", .c1$Characteristic[.hdr], "**")
.c1[is.na(.c1)] <- ""
names(.c1) <- c("Characteristic", "All patients", "Acute myocardial infarction", "Acute stroke", "Heart failure")
T_C1 <- .c1; addXL("table_c1_characteristics", A$c1)

# Severity validation
.s <- A$severity
T_SEV <- data.frame(`Severity group` = as.character(.s$severity), Patients = fmt(.s$n), `Mean stay (days)` = sprintf("%.1f", .s$mean_LOS),
  `Median stay (days)` = sprintf("%.0f", .s$median_LOS), `Mean claim (million IDR)` = sprintf("%.2f", .s$mean_cost_Rp_M),
  `Died in hospital (%)` = sprintf("%.1f", .s$in_hosp_death), `Died during follow-up (%)` = sprintf("%.1f", .s$all_death_pct), check.names = FALSE)
addXL("severity_validation", A$severity)

# Survival at one, three and five years
.se <- A$surv_est; .sa <- A$surv_all
.wide <- function(d, lab) { r <- sapply(c(1, 3, 5), function(y) { i <- d[year == y]; ci1(i[[2]], i[[3]], i[[4]]) }); c(lab, r) }
.rows <- lapply(names(TYPE_LAB), function(t) .wide(.se[type == t, .(year, surv_pct, lower, upper)], TYPE_LAB[[t]]))
.rows <- c(list(.wide(.sa[, .(year, surv, lower, upper)], "All patients")), .rows)
T_SURV <- as.data.frame(do.call(rbind, .rows)); names(T_SURV) <- c("Type of event", "One year", "Three years", "Five years")
addXL("survival_estimates", rbind(data.frame(type = "All patients", .sa), setNames(data.frame(type = relab(.se$type, TYPE_LAB), .se[, .(year, surv_pct, lower, upper)]), c("type", "year", "surv", "lower", "upper"))))

# Patients by year of the first discharge
.co <- A$cohort
T_YEAR_DT <- .co[, .(Patients = .N, Deaths = sum(event_death), Median = median(surv_yr)), by = year][order(year)]
T_YEAR <- data.frame(Year = T_YEAR_DT$year, Patients = fmt(T_YEAR_DT$Patients), `Deaths recorded` = fmt(T_YEAR_DT$Deaths),
                     `Median follow-up (years)` = sprintf("%.1f", T_YEAR_DT$Median), check.names = FALSE)
addXL("patients_by_year", T_YEAR_DT)

# Hazard ratios: the full tables, and the comparison of the two models for the tier and the main factors
.hr_tab <- function(d) data.frame(Term = relab(d$term, TERM_LAB), `Hazard ratio (95% confidence interval)` = ci(d$hr, d$hr_lower, d$hr_upper), `p-value` = fmt_p(d$p_value), check.names = FALSE)
T_COX_FIXED <- .hr_tab(A$cox_fixed); addXL("cox_death_fixed_tier", A$cox_fixed)
T_COX_TV    <- .hr_tab(A$cox_tv);    addXL("cox_death_tier_each_year", A$cox_tv)
T_COX_READM <- .hr_tab(A$cox_readm); addXL("cox_readmission", A$cox_readm)
.f <- A$cox_fixed; .t <- A$cox_tv
.pair <- list(c("adherence_yr14-7", "adherence_tv4-7", "4 to 7 visits (against fewer than 4)"), c("adherence_yr18-12", "adherence_tv8-12", "8 to 12 visits (against fewer than 4)"),
  c("adherence_yr1>12", "adherence_tv>12", "More than 12 visits (against fewer than 4)"), c("index_typeAcute Stroke", "index_typeAcute Stroke", TERM_LAB[["index_typeAcute Stroke"]]),
  c("index_typeHeart Failure", "index_typeHeart Failure", TERM_LAB[["index_typeHeart Failure"]]), c("severityModerate", "severityModerate", TERM_LAB[["severityModerate"]]),
  c("severitySevere", "severitySevere", TERM_LAB[["severitySevere"]]), c("sexFemale", "sexFemale", TERM_LAB[["sexFemale"]]))
T_COMPARE <- do.call(rbind, lapply(.pair, function(p) { a <- .f[term == p[1]]; b <- .t[term == p[2]]
  data.frame(Term = p[3], `Tier of the first year fixed` = ci(a$hr, a$hr_lower, a$hr_upper), `Tier of each follow-up year` = ci(b$hr, b$hr_lower, b$hr_upper), check.names = FALSE) }))
addXL("cox_compare_fixed_vs_tv", A$compare_hr)

# Test of proportional hazards
.zf <- A$zph_fixed; .zt <- A$zph_tv
.zl <- function(x) relab(ifelse(x %in% c("adherence_yr1", "adherence_tv"), "adherence_yr1", x), TERM_LAB)
T_ZPH <- data.frame(Term = .zl(.zf$term), `Model with the tier fixed: chi-square` = sprintf("%.1f", .zf$chisq), df = .zf$df, `p-value` = fmt_p(.zf$p),
  `Model with the tier of each year: chi-square` = sprintf("%.1f", .zt$chisq), `p-value of that model` = fmt_p(.zt$p), check.names = FALSE)
names(T_ZPH) <- c("Term", "Fixed tier: chi-square", "df", "Fixed tier: p-value", "Tier of each year: chi-square", "Tier of each year: p-value")
addXL("zph_tests", rbind(data.frame(model = "fixed", A$zph_fixed), data.frame(model = "tv", A$zph_tv)))

# Cumulative incidence of the first readmission
.re <- A$readm_est
T_READM <- do.call(rbind, lapply(names(TYPE_LAB), function(t) { d <- .re[type == t]
  data.frame(`Type of event` = TYPE_LAB[[t]], `One year` = sprintf("%.1f", d[year == 1]$readm_pct), `Three years` = sprintf("%.1f", d[year == 3]$readm_pct),
             `Five years` = sprintf("%.1f", d[year == 5]$readm_pct), check.names = FALSE) }))
addXL("readmission_estimates", .re)

# Inputs of the simulation, annual probabilities by tier, transitions
.p <- A$params; .cs <- A$costs
T_PARAMS <- data.frame(Quantity = c("Annual probability of death (%)", "Annual probability of readmission (%)", "Probability of staying in the state the next year (%)",
    "Share of the patients at the start (%)", "Cost charged for each year in the state (million IDR)", "Cost of a readmission (million IDR)"),
  `Adherent state (8 or more visits)` = c(sprintf("%.2f", .p$p_death_adh * 100), sprintf("%.2f", .p$p_readm_adh * 100), sprintf("%.2f", .p$p_stay_adh * 100),
    sprintf("%.1f", .p$init_adh_pct * 100), sprintf("%.2f", .cs$cost_adh_annual / 1e6), sprintf("%.2f", .cs$cost_readm_event / 1e6)),
  `Non-adherent state (fewer than 8 visits)` = c(sprintf("%.2f", .p$p_death_nonadh * 100), sprintf("%.2f", .p$p_readm_nonadh * 100), sprintf("%.2f", .p$p_stay_nonadh * 100),
    sprintf("%.1f", (1 - .p$init_adh_pct) * 100), "0", sprintf("%.2f", .cs$cost_readm_event / 1e6)), check.names = FALSE)
addXL("simulation_parameters", data.frame(parameter = names(unlist(.p)), value = unlist(.p)))
.tp <- A$tp
T_TP <- data.frame(`Tier of visits in the year` = as.character(.tp$adherence), `Person-years` = fmt(.tp$n_py), `Annual probability of death (%)` = sprintf("%.2f", .tp$p_death * 100),
  `Annual probability of readmission (%)` = sprintf("%.2f", .tp$p_readm * 100), check.names = FALSE)
addXL("annual_probabilities_by_tier", .tp)
.tr <- A$adh_trans[order(from, to)]
T_TRANS <- data.frame(`Tier of the current year` = as.character(.tr$from), `Tier of the next year` = as.character(.tr$to), `Patient-years` = fmt(.tr$n),
  `Per cent of the current tier` = sprintf("%.1f", .tr$pct), check.names = FALSE)

# Table C4: simulation results
.ss <- A$sim_summary
T_SIM <- data.frame(Scenario = relab(.ss$scenario, c("Base Case" = "Base case", "+10% Adherence" = "+10 points", "+20% Adherence" = "+20 points", "+50% Adherence" = "+50 points")),
  `Alive after ten years (%)` = ci1(.ss$survival_mean, .ss$survival_lo, .ss$survival_hi),
  Deaths = sprintf("%s (%s to %s)", fmt(.ss$deaths_mean), fmt(.ss$deaths_lo), fmt(.ss$deaths_hi)),
  Readmissions = sprintf("%s (%s to %s)", fmt(.ss$readm_mean), fmt(.ss$readm_lo), fmt(.ss$readm_hi)),
  `Deaths averted` = fmt(.ss$deaths_averted), `Readmissions added` = fmt(-.ss$readm_averted), `Cost added (billion IDR)` = sprintf("%.1f", .ss$cost_diff_bn), check.names = FALSE)
