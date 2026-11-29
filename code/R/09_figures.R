# Step 9. Figures of the paper, one function per figure. Each draws its chart(s) with the chart theme of R/06_house.R, writes the numbers it shows to
# outputs/tables/<sheet>.csv (addXL) and a copy of the figure to outputs/figures/ (svg and png). The title, the unit and the limit of each figure are
# written in its caption in the text (labs() of R/06_house.R drops any title, subtitle and caption). Reads the list A of R/05_load.R and the colours of
# R/06_house.R; every chart has black x and y axes (theme_arc).

dir.create(file.path(OUT_DIR, "figures"), recursive = TRUE, showWarnings = FALSE)
.save <- function(p, name, w, h) {                 # copy of the figure for the outputs folder
  ggplot2::ggsave(file.path(OUT_DIR, "figures", paste0(name, ".svg")), plot = p, width = w, height = h, units = "in")
  ggplot2::ggsave(file.path(OUT_DIR, "figures", paste0(name, ".png")), plot = p, width = w, height = h, units = "in", dpi = 200, bg = "white")
  invisible(p)
}
.panels <- function(a, b, ...) (a | b) + patchwork::plot_annotation(tag_levels = "A", theme = theme(plot.tag = element_text(face = "bold", size = 12)))

# Figure 1: Kaplan-Meier survival, overall (A) and by type of event (B). Reads A$dt_overall, A$dt_type.
f_km <- function() {
  dt_overall <- A$dt_overall; dt_type <- copy(A$dt_type)
  addXL("km_overall", dt_overall[, .(time_years = time, survival_pct = surv * 100, lower_pct = lower * 100, upper_pct = upper * 100)])
  addXL("km_by_type", dt_type[, .(type = relab(strata, TYPE_LAB), time_years = time, survival_pct = surv * 100)])
  pA <- ggplot(dt_overall, aes(x = time, y = surv * 100)) +
    geom_step(linewidth = 1.0, color = "#1A1A1A") +
    geom_step(aes(y = lower * 100), linetype = "dashed", alpha = 0.4, color = "#1A1A1A") +
    geom_step(aes(y = upper * 100), linetype = "dashed", alpha = 0.4, color = "#1A1A1A") +
    scale_x_continuous(breaks = 0:10, limits = c(0, 10)) + scale_y_continuous(limits = c(0, 100)) +
    labs(x = "Years since discharge", y = "Alive (%)") + theme_pph(legend_pos = "none")
  pB <- ggplot(dt_type, aes(x = time, y = surv * 100, color = strata)) +
    geom_step(linewidth = 1.0) +
    scale_color_manual(values = PAL_INDEX, labels = TYPE_LAB, name = NULL) +
    scale_x_continuous(breaks = 0:10, limits = c(0, 10)) + scale_y_continuous(limits = c(0, 100)) +
    labs(x = "Years since discharge", y = "Alive (%)") + theme_pph(legend_pos = "bottom")
  p <- .panels(pA, pB); .save(p, "FigC1_KM_Survival", 9, 4.6); p
}

# Figure 2: Kaplan-Meier survival from the landmark by tier of the first year. Reads A$dt_adh.
f_landmark <- function() {
  dt_adh <- copy(A$dt_adh)
  addXL("km_landmark_by_tier", dt_adh[, .(tier = strata, time_years_since_landmark = time, survival_pct = surv * 100)])
  dt_adh[, strata := factor(strata, levels = ADHERENCE_LABELS)]
  p <- ggplot(dt_adh, aes(x = time, y = surv * 100, color = strata)) +
    geom_step(linewidth = 1.0) +
    scale_color_manual(values = PAL_ADHERE, name = "Visits in the first year") +
    scale_x_continuous(breaks = 0:9, limits = c(0, 9)) + scale_y_continuous(limits = c(0, 100)) +
    labs(x = "Years since the landmark at one year after discharge", y = "Alive (%)") + theme_pph()
  .save(p, "FigC2_KM_Adherence", 8, 5); p
}

# Figure 3: forest plot of the hazard ratios of the model with the tier of each year. Reads A$forest.
f_forest <- function() {
  fd <- copy(A$forest)
  fd[, lab := relab(as.character(term), TERM_LAB)]
  fd[, lab := factor(lab, levels = lab)]
  addXL("forest_tv", fd[, .(term = lab, hr, hr_lower, hr_upper)])
  p <- ggplot(fd, aes(x = hr, y = lab)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "#888888") +
    geom_point(size = 2.4, color = .lead) +
    geom_errorbar(aes(xmin = hr_lower, xmax = hr_upper), width = 0.25, color = .lead, orientation = "y") +
    geom_text(aes(x = hr_upper, label = sprintf("%.2f (%.2f to %.2f)", hr, hr_lower, hr_upper)), hjust = -0.08, size = 2.9, color = "#333333") +
    scale_x_log10(expand = expansion(mult = c(0.05, 0.55))) +
    labs(x = "Hazard ratio (logarithmic scale)", y = NULL) + theme_pph(legend_pos = "none") +
    theme(axis.text.y = element_text(size = 8.5))
  .save(p, "FigC3_Forest_Plot", 9, 5.6); p
}

# Figure 4: cumulative incidence of the first readmission, overall (A) and by type of event (B). Reads A$dt_ra, A$dt_rt.
f_readm <- function() {
  dt_ra <- A$dt_ra; dt_rt <- A$dt_rt
  addXL("readmission_overall", dt_ra[, .(time_years = time, cumulative_incidence_pct = (1 - surv) * 100)])
  addXL("readmission_by_type", dt_rt[, .(type = relab(strata, TYPE_LAB), time_years = time, cumulative_incidence_pct = (1 - surv) * 100)])
  pA <- ggplot(dt_ra, aes(x = time, y = (1 - surv) * 100)) +
    geom_step(linewidth = 1.0, color = .lead) +
    scale_x_continuous(breaks = 0:10, limits = c(0, 10)) +
    labs(x = "Years since discharge", y = "Readmitted (%)") + theme_pph(legend_pos = "none")
  pB <- ggplot(dt_rt, aes(x = time, y = (1 - surv) * 100, color = strata)) +
    geom_step(linewidth = 1.0) +
    scale_color_manual(values = PAL_INDEX, labels = TYPE_LAB, name = NULL) +
    scale_x_continuous(breaks = 0:10, limits = c(0, 10)) +
    labs(x = "Years since discharge", y = "Readmitted (%)") + theme_pph(legend_pos = "bottom")
  p <- .panels(pA, pB); .save(p, "FigC4_Readmission_KM", 9, 4.6); p
}

# Figure 5: mean visits by follow-up year and source (A) and share of patients by tier (B). Reads A$visit_trend, A$adh_yr_pct.
f_visits <- function() {
  vt <- copy(A$visit_trend); ap <- copy(A$adh_yr_pct)
  addXL("visits_by_year_source", vt[order(fu_year, source)][, .(follow_up_year = fu_year, source = relab(source, SRC_LAB), patients_with_a_visit = n_patients, mean_visits = mean_visits)])
  addXL("tier_by_year", ap[order(fu_year, adherence)][, .(follow_up_year = fu_year, tier = adherence, patient_years = n, pct = pct)])
  pA <- ggplot(vt, aes(x = fu_year, y = mean_visits, fill = source)) +
    geom_col(position = "stack", alpha = 0.9, width = 0.7) +
    scale_fill_manual(values = COL_SRC, labels = SRC_LAB, name = NULL) +
    scale_x_continuous(breaks = 1:9) +
    labs(x = "Follow-up year", y = "Visits per patient with a visit") + theme_pph()
  pB <- ggplot(ap, aes(x = fu_year, y = pct, fill = adherence)) +
    geom_area(position = "stack", alpha = 0.9) +
    scale_fill_manual(values = PAL_ADHERE, name = "Visits in the year") +
    scale_x_continuous(breaks = 1:9) + scale_y_continuous(labels = \(x) paste0(x, "%")) +
    labs(x = "Follow-up year", y = "Patients (%)") + theme_pph()
  p <- .panels(pA, pB); .save(p, "FigC5_Adherence_Patterns", 9, 4.6); p
}

# Figure 6: change of tier of visits from one follow-up year to the next (heat map). Reads A$adh_trans.
f_trans <- function() {
  at <- copy(A$adh_trans)
  addXL("tier_transitions", at[order(from, to)][, .(from_tier = from, to_tier = to, patient_years = n, pct_of_row = pct)])
  p <- ggplot(at, aes(x = to, y = from, fill = pct)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = sprintf("%.0f%%", pct), colour = pct > 40), size = 4, fontface = "bold", show.legend = FALSE) + scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "black")) +
    scale_fill_gradient(low = "#F7F7F7", high = .lead, name = "%") +
    labs(x = "Tier of the next year", y = "Tier of the current year") +
    theme_pph(legend_pos = "right") + theme(axis.text = element_text(size = 10))
  .save(p, "FigC6_Adherence_Transitions", 7, 4.8); p
}

# Figure 7: simulated survival by scenario (A) and deaths averted against the base case (B). Reads A$trace, A$sim_summary.
f_sim <- function() {
  td <- copy(A$trace); ss <- copy(A$sim_summary); base <- ss[scenario == "Base Case"]
  addXL("simulation_trace", td[, .(scenario = relab(scenario, SCEN_LAB), year, alive_per_10000 = alive)])
  addXL("simulation_summary", ss[, .(scenario = relab(scenario, SCEN_LAB), survival_mean, survival_lo, survival_hi, deaths_mean, deaths_lo, deaths_hi,
                                      readm_mean, readm_lo, readm_hi, cost_mean, cost_lo, cost_hi, deaths_averted, readm_averted, cost_diff_bn)])
  pA <- ggplot(td, aes(x = year, y = alive / N_SIM * 100, color = scenario, group = scenario)) +
    geom_line(linewidth = 1.0) + geom_point(size = 1.8) +
    scale_color_manual(values = COL_SCEN, labels = SCEN_LAB, name = "Scenario") +
    scale_x_continuous(breaks = 0:10) +
    labs(x = "Year", y = "Alive (%)") + theme_pph()
  pB <- ggplot(ss[scenario != "Base Case"], aes(x = scenario, y = deaths_averted, fill = scenario)) +
    geom_col(alpha = 0.9, width = 0.6, show.legend = FALSE) +
    geom_errorbar(aes(ymin = base$deaths_mean - deaths_hi, ymax = base$deaths_mean - deaths_lo), width = 0.2) +
    geom_text(aes(y = base$deaths_mean - deaths_lo, label = round(deaths_averted)), vjust = -0.6, size = 3.6, fontface = "bold") +
    scale_fill_manual(values = COL_SCEN) + scale_x_discrete(labels = SCEN_LAB) +
    labs(x = NULL, y = "Deaths averted per 10,000") + theme_pph(legend_pos = "none")
  p <- .panels(pA, pB); .save(p, "FigC7_Microsimulation", 9, 4.6); p
}

# Figure of the framework: the care pathway, what claims record at each step and what lies outside claims. Draws boxes only; no estimate.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("First acute admission and discharge", "Follow-up visits in primary care and in hospital outpatient care", "Medicines, blood pressure and risk factors",
            "Return to hospital with a cardiovascular diagnosis", "Death")
  seen <- c("Hospital claim with the primary diagnosis, severity group, length of stay and amount", "Count of visits by source and follow-up year; primary-care visits whatever the diagnosis",
            "Not recorded in the sample", "Later admission with a cardiovascular primary diagnosis", "Death in hospital, or the year of death in the membership file")
  hyp  <- c("H2, H5", "H3, H4", "H4", "H6, H7", "H1, H2, H5")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: patients who never reach a facility that files a claim, care outside JKN, the reason for each visit, the treatment given, the cause of death")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.1
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 90), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}
