# Step 8. The register of every number quoted in the text: each key is computed once here from the list of estimates A and the cohort, formatted once, and read in the
# text as `r N$key$text`. The values of studies outside the data (the sources of the Introduction and the Discussion) are written here with their source. Reads A (R/05_load.R)
# and the tables of R/10_tables.R; writes nothing (the register is written to outputs/_numbers.csv at the end of the render).

co  <- A$cohort
C   <- A$counts
ty  <- function(t) co[index_type == t]
sh  <- function(x, d = 1) pct(100 * x, d)                 # a share (0 to 1) as per cent
hr1 <- function(d, term) d[term == term_][1]
hrp <- function(d, tm) sprintf("%.2f", d[term == tm]$hr)                                   # point estimate
hrc <- function(d, tm) { r <- d[term == tm]; sprintf("%.2f (%.2f to %.2f)", r$hr, r$hr_lower, r$hr_upper) }   # with the 95% confidence interval

# ---- cohort and index admission ------------------------------------------------------------------------------------------------
num("n_cohort", C$n_cohort, f(C$n_cohort, 0))
for (k in c("mi", "stroke", "hf")) {
  t <- c(mi = "Acute MI", stroke = "Acute Stroke", hf = "Heart Failure")[[k]]; d <- ty(t)
  num(paste0("n_", k), nrow(d), f(nrow(d), 0)); num(paste0("p_", k), nrow(d) / nrow(co), sh(nrow(d) / nrow(co)))
  num(paste0("age_", k), median(d$age), f(median(d$age), 0))
  num(paste0("male_", k), mean(d$sex == "Male"), sh(mean(d$sex == "Male")))
  num(paste0("sev_", k), mean(d[!is.na(severity)]$severity == "Severe"), sh(mean(d[!is.na(severity)]$severity == "Severe")))
}
num("age_med", median(co$age), f(median(co$age), 0))
num("p_male", mean(co$sex == "Male"), sh(mean(co$sex == "Male")))
num("sev_all", mean(co[!is.na(severity)]$severity == "Severe"), sh(mean(co[!is.na(severity)]$severity == "Severe")))
num("seg_ppu", mean(co[!is.na(segment)]$segment == "PPU"), sh(mean(co[!is.na(segment)]$segment == "PPU")))
num("isl_jawa", mean(co$island == "Jawa"), sh(mean(co$island == "Jawa")))
num("n_follow", A$flow$N[3], f(A$flow$N[3], 0)); num("p_follow", A$flow$N[3] / A$flow$N[1], sh(A$flow$N[3] / A$flow$N[1]))
.sv <- A$severity
for (g in c("mild", "mod", "sev")) { i <- c(mild = 1, mod = 2, sev = 3)[[g]]
  num(paste0("los_", g), .sv$mean_LOS[i], sprintf("%.1f", .sv$mean_LOS[i])); num(paste0("cl_", g), .sv$mean_cost_Rp_M[i], sprintf("%.2f", .sv$mean_cost_Rp_M[i]))
  num(paste0("ih_", g), .sv$in_hosp_death[i], pct(.sv$in_hosp_death[i], 1)) }

# ---- data checks ---------------------------------------------------------------------------------------------------------------------
stopifnot(!anyNA(co$age), !anyNA(co$los), !anyNA(co$claim_idr), !anyNA(co$sex), !anyNA(co$island))      # the text says these fields are complete
.yr <- co[, .(n = .N, med = median(surv_yr)), by = year][order(year)]
for (y in c(2015, 2019, 2020, 2021, 2024)) num(paste0("idx_", y), .yr[year == y]$n, f(.yr[year == y]$n, 0))
num("fu_2015", .yr[year == 2015]$med, sprintf("%.1f", .yr[year == 2015]$med)); num("fu_2024", .yr[year == 2024]$med, sprintf("%.1f", .yr[year == 2024]$med))
.chg <- (.yr[year == 2020]$n / .yr[year == 2019]$n - 1) * 100
num("idx_chg", .chg, paste0("a fall of ", f(abs(.chg), 1), "%"))
num("n_zero", sum(co$surv_days == 0), f(sum(co$surv_days == 0), 0)); num("p_zero", mean(co$surv_days == 0), sh(mean(co$surv_days == 0)))
num("n_inhosp", C$n_inhosp, f(C$n_inhosp, 0))
.z <- co[surv_days == 0]
.zd <- nrow(.z[inhospital_death == FALSE & event_death == TRUE]); .zc <- nrow(.z[event_death == FALSE]); .zi <- nrow(.z[event_death == FALSE & final_status == "Inactive"])
stopifnot(C$n_inhosp + .zd + .zc == nrow(.z))                                    # the three groups add up to all patients with a time of zero
num("n_zero_death", .zd, f(.zd, 0)); num("n_zero_cens", .zc, f(.zc, 0)); num("n_zero_inact", .zi, f(.zi, 0))
num("n_death_early", co[, sum(ever_dead & death_year < year, na.rm = TRUE)], f(co[, sum(ever_dead & death_year < year, na.rm = TRUE)], 0))
num("n_sev_na", sum(is.na(co$severity)), f(sum(is.na(co$severity)), 0)); num("n_seg_na", sum(is.na(co$segment)), f(sum(is.na(co$segment)), 0))
for (k in c("n_readm_rows", "n_readm_pat", "n_op_rows", "n_op_pat", "n_fktp_rows", "n_fktp_pat", "n_member_rows")) num(k, C[[k]], f(C[[k]], 0))

# ---- survival ---------------------------------------------------------------------------------------------------------------------------
.sa <- A$surv_all; .se <- A$surv_est
num("s1", .sa[year == 1]$surv, pct(.sa[year == 1]$surv, 1)); num("s1ci", 0, paste0(pct(.sa[year == 1]$lower, 1), " to ", pct(.sa[year == 1]$upper, 1)))
num("s5", .sa[year == 5]$surv, pct(.sa[year == 5]$surv, 1)); num("s5ci", 0, paste0(pct(.sa[year == 5]$lower, 1), " to ", pct(.sa[year == 5]$upper, 1)))
for (k in c("mi", "stroke", "hf")) { t <- c(mi = "Acute MI", stroke = "Acute Stroke", hf = "Heart Failure")[[k]]
  for (y in c(1, 5)) num(paste0("s", y, "_", k), .se[type == t & year == y]$surv_pct, pct(.se[type == t & year == y]$surv_pct, 1)) }
num("n_deaths", C$n_deaths, f(C$n_deaths, 0)); num("p_deaths", C$n_deaths / C$n_cohort, sh(C$n_deaths / C$n_cohort))
num("med_fu", C$med_fu, sprintf("%.1f", C$med_fu)); num("q_fu", 0, paste0(sprintf("%.1f", C$q1_fu), " to ", sprintf("%.1f", C$q3_fu)))
num("p_inhosp_deaths", C$n_inhosp / C$n_deaths, sh(C$n_inhosp / C$n_deaths))
num("n_surv_idx", C$n_surv_idx, f(C$n_surv_idx, 0))
.f <- A$cox_fixed; .t <- A$cox_tv; .r <- A$cox_readm
num("hr_age", 0, hrp(.f, "age")); num("hr_female", 0, hrp(.f, "sexFemale")); num("hr_stroke", 0, hrp(.f, "index_typeAcute Stroke")); num("hr_hf", 0, hrp(.f, "index_typeHeart Failure"))
num("hr_mod", 0, hrp(.f, "severityModerate")); num("hr_sev", 0, hrp(.f, "severitySevere"))
num("hr_pbid", 0, hrp(.f, "segmentPBI-APBD")); num("hr_pbpu", 0, hrp(.f, "segmentPBPU")); num("hr_ppu", 0, hrp(.f, "segmentPPU")); num("hr_bp", 0, hrp(.f, "segmentBP"))
num("hr_sum", 0, hrp(.f, "islandSumatera"))
for (i in c("Kalimantan", "Sulawesi", "Bali-NT", "Mal-Papua")) stopifnot(.f[term == paste0("island", i)]$hr_lower < 1, .f[term == paste0("island", i)]$hr_upper > 1)   # "the intervals of the other islands include one"

# ---- visits -----------------------------------------------------------------------------------------------------------------------------
.tier <- co[, .N, by = adherence_yr1][order(adherence_yr1)]
for (i in 1:4) num(paste0("p_tier", i), .tier$N[i] / nrow(co), sh(.tier$N[i] / nrow(co)))
.lm <- A$landmark_n
num("n_lm", C$n_lm, f(C$n_lm, 0))
for (i in 1:4) num(paste0("lm_p", i), .lm$N[i] / sum(.lm$N), sh(.lm$N[i] / sum(.lm$N)))
num("n_yr1_zero", C$n_yr1_zero, f(C$n_yr1_zero, 0)); num("p_yr1_zero", C$n_yr1_zero / C$n_cohort, sh(C$n_yr1_zero / C$n_cohort)); num("yr1_med", C$yr1_med, f(C$yr1_med, 0))
.vt <- A$visit_trend
.v1 <- .vt[fu_year == 1, .(v = sum(mean_visits * n_patients)), by = source]
num("p_fktp_visits", .v1[source == "FKTP"]$v / sum(.v1$v), sh(.v1[source == "FKTP"]$v / sum(.v1$v)))
num("fktp_y1", .vt[fu_year == 1 & source == "FKTP"]$mean_visits, sprintf("%.1f", .vt[fu_year == 1 & source == "FKTP"]$mean_visits))
num("fktp_y8", .vt[fu_year == 8 & source == "FKTP"]$mean_visits, sprintf("%.1f", .vt[fu_year == 8 & source == "FKTP"]$mean_visits))
num("op_y1", .vt[fu_year == 1 & source == "FKRTL_OP"]$mean_visits, sprintf("%.1f", .vt[fu_year == 1 & source == "FKRTL_OP"]$mean_visits))
.tr <- A$adh_trans; .trp <- function(a, b) .tr[from == a & to == b]$pct
num("tr_low_stay", .trp("<4", "<4"), pct(.trp("<4", "<4"), 1)); num("tr_high_stay", .trp(">12", ">12"), pct(.trp(">12", ">12"), 1))
num("tr_47_low", .trp("4-7", "<4"), pct(.trp("4-7", "<4"), 1)); num("tr_812_low", .trp("8-12", "<4"), pct(.trp("8-12", "<4"), 1))

# ---- visits and survival ---------------------------------------------------------------------------------------------------------------
num("lr_chisq", A$logrank$chisq, sprintf("%.1f", A$logrank$chisq)); num("lr_p", A$logrank$p, if (A$logrank$p < 0.001) "<0.001" else sprintf("%.3f", A$logrank$p))
for (k in c("47", "812", "12")) { tm <- c("47" = "4-7", "812" = "8-12", "12" = ">12")[[k]]
  num(paste0("hrf_", k), 0, hrc(.f, paste0("adherence_yr1", tm))); num(paste0("hrf_", k, "p"), 0, hrp(.f, paste0("adherence_yr1", tm)))
  num(paste0("hrt_", k), 0, hrc(.t, paste0("adherence_tv", tm))); num(paste0("hrt_", k, "p"), 0, hrp(.t, paste0("adherence_tv", tm)))
  num(paste0("hrr_", k), 0, hrc(.r, paste0("adherence_yr1", tm))); num(paste0("hrr_", k, "p"), 0, hrp(.r, paste0("adherence_yr1", tm))) }
num("hrt_stroke", 0, hrp(.t, "index_typeAcute Stroke")); num("hrt_hf", 0, hrp(.t, "index_typeHeart Failure"))
num("hrr_stroke", 0, hrp(.r, "index_typeAcute Stroke")); num("hrr_hf", 0, hrp(.r, "index_typeHeart Failure"))
.tp <- A$tp
num("tp_low", 0, pct(.tp[adherence == "<4"]$p_death * 100, 1)); num("tp_high", 0, pct(.tp[adherence == ">12"]$p_death * 100, 1))
num("tv_rows", A$tv$rows, f(A$tv$rows, 0)); num("tv_pat", A$tv$patients, f(A$tv$patients, 0)); num("tv_events", A$tv$events, f(A$tv$events, 0))
.zf <- A$zph_fixed; .zt <- A$zph_tv
num("zph_f_global", 0, fmt_p(.zf[term == "GLOBAL"]$p)); num("zph_t_global", 0, fmt_p(.zt[term == "GLOBAL"]$p))
num("zph_f_tier", 0, fmt_p(.zf[term == "adherence_yr1"]$p)); num("zph_t_tier", 0, fmt_p(.zt[term == "adherence_tv"]$p))
num("cox_fixed_n", A$cox_fixed_n, f(A$cox_fixed_n, 0)); num("cox_readm_n", A$cox_readm_n, f(A$cox_readm_n, 0))
# the text says that the type of event and the segment fail the test in both models
stopifnot(.zf[term %in% c("index_type", "segment")]$p < 0.05, .zt[term %in% c("index_type", "segment")]$p < 0.05)

# ---- readmission -----------------------------------------------------------------------------------------------------------------------
.cs <- co[inhospital_death == FALSE]; num("n_readm_surv", sum(.cs$readmitted), f(sum(.cs$readmitted), 0)); num("p_readm_surv", mean(.cs$readmitted), sh(mean(.cs$readmitted)))
num("n_dead_readm", C$n_readm - sum(.cs$readmitted), f(C$n_readm - sum(.cs$readmitted), 0))   # patients recorded dead at the first admission who have a later admission; prints "fewer than 10" under 10 (R/sdc.R)
.re <- A$readm_est
for (k in c("mi", "stroke", "hf")) { t <- c(mi = "Acute MI", stroke = "Acute Stroke", hf = "Heart Failure")[[k]]
  for (y in c(1, 5)) num(paste0("ri", y, "_", k), .re[type == t & year == y]$readm_pct, pct(.re[type == t & year == y]$readm_pct, 1)) }

# ---- simulation ------------------------------------------------------------------------------------------------------------------------
.p <- A$params; .ss <- A$sim_summary
num("n_sim", N_SIM, f(N_SIM, 0)); num("n_iter", N_ITER, f(N_ITER, 0)); num("init_adh", .p$init_adh_pct, sh(.p$init_adh_pct))
num("p_death_adh", .p$p_death_adh, pct(.p$p_death_adh * 100, 2)); num("p_death_nonadh", .p$p_death_nonadh, pct(.p$p_death_nonadh * 100, 2))
num("p_readm_adh", .p$p_readm_adh, pct(.p$p_readm_adh * 100, 2)); num("p_readm_nonadh", .p$p_readm_nonadh, pct(.p$p_readm_nonadh * 100, 2))
num("p_stay_adh", .p$p_stay_adh, pct(.p$p_stay_adh * 100, 2)); num("p_stay_nonadh", .p$p_stay_nonadh, pct(.p$p_stay_nonadh * 100, 2))
num("py_complete", A$py_counts$complete_grid, f(A$py_counts$complete_grid, 0))
.sc <- c(base = "Base Case", `10` = "+10% Adherence", `20` = "+20% Adherence", `50` = "+50% Adherence")
for (k in names(.sc)) { d <- .ss[scenario == .sc[[k]]]
  num(paste0("sim_", k, "_deaths"), d$deaths_mean, f(d$deaths_mean, 0)); num(paste0("sim_", k, "_surv"), d$survival_mean, pct(d$survival_mean, 1))
  num(paste0("sim_", k, "_readm"), d$readm_mean, f(d$readm_mean, 0)); num(paste0("sim_", k, "_av"), d$deaths_averted, f(d$deaths_averted, 0)) }
num("sim_20_rise", -.ss[scenario == "+20% Adherence"]$readm_averted, f(-.ss[scenario == "+20% Adherence"]$readm_averted, 0))
stopifnot(.ss[scenario == "+20% Adherence"]$readm_averted < 0)                                  # the text says readmissions rise

# ---- values of studies outside the data, with the source of each ----------------------------------------------------------------------
num("gbd_cvd", 18.6, "18.6 million"); num("gbd_ihd", 9.14, "9.14 million"); num("gbd_stroke", 6.55, "6.55 million")   # Roth 2020: deaths in 2019
num("hardie_cf", 4.8, "4.8%"); num("hardie_ratio", 2.3, "2.3"); num("hardie_dead", 79, "79%")                               # Hardie 2003: Perth, 10 years after first-ever stroke
num("dharm_hf", 24.8, "24.8%"); num("dharm_mi", 19.9, "19.9%")                                                           # Dharmarajan 2013: 30-day readmission, Medicare
num("yusuf_apl", 25.3, "25.3%"); num("yusuf_bb", 17.4, "17.4%"); num("yusuf_ace", 19.5, "19.5%"); num("yusuf_stat", 14.6, "14.6%")   # Yusuf 2011: PURE, use of drugs
num("ho_hr", 3.81, "3.81")                                                                                                # Ho 2006: stopping all three medicines, 12-month mortality
num("chow_stat", 0.55, "0.55")                                                                                            # Chowdhury 2013: good against poor adherence to statins, all-cause mortality (relative risk)
num("simpson_or", 0.56, "0.56"); num("simpson_or_all", 0.56, "0.56")                                                     # Simpson 2006: good adherence to placebo; to any drug therapy
num("nug_fall", 27.8, "27.8%")                                                                                            # Nugraheni 2023: fall in patients at referral facilities, 2019 to 2020
