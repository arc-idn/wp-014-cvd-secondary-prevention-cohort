# Step 11. Companion workbook: every exhibit wrote the numbers it shows to the list XL (R/06_house.R, addXL); this step writes them as one workbook,
# one sheet per exhibit, to outputs/cvd_cohort_companion_tables.xlsx. Reads XL; writes the workbook.
write_workbook <- function() {
  XL2 <- XL[!vapply(XL, function(d) is.null(d) || nrow(d) == 0, logical(1))]
  names(XL2) <- substr(make.unique(names(XL2)), 1, 31)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, "cvd_cohort_companion_tables.xlsx"))
  invisible(length(XL2))
}
