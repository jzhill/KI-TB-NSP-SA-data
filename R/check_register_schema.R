# check_register_schema.R
# Run LOCALLY (needs KI_TB_REGISTER_TABLES set). Prints the structure of the
# real register tables: column names, and the distinct labels of the category
# columns. It prints NO counts, rates or other numbers, so the output can be
# pasted to Claude to align the dummy tables and figure code with the real
# labels without sharing any register data (D-006).

source(here::here("R", "00_setup.R"))
if (register_mode() != "local") stop("Set KI_TB_REGISTER_TABLES first (see R/04_register.R).")

tables <- c("notifications_by_year", "by_geography_year", "by_age_sex_year",
            "by_bact_site_year", "plot_trend_child", "plot_trend_bc",
            "plot_cnr_total_island", "plot_cnr_total_oi_st")
numeric_like <- c("year", "numerator", "denominator", "value", "n", "prop",
                  "pop", "population", "cnr", "month")

for (t in tables) {
  f <- file.path(register_dir(), paste0(t, ".csv"))
  if (!file.exists(f)) { cat("\n##", t, ": not found\n"); next }
  d <- read_csv(f, show_col_types = FALSE, guess_max = 1e5)
  cat("\n##", t, "\nColumns:", paste(names(d), collapse = ", "), "\n")
  yrs <- if ("year" %in% names(d)) range(d$year, na.rm = TRUE) else NA
  cat("Year range:", paste(yrs, collapse = "-"), "\n")
  for (col in names(d)) {
    if (col %in% numeric_like || is.numeric(d[[col]])) next
    vals <- sort(unique(as.character(d[[col]])))
    if (col == "notes") vals <- head(vals, 5)
    cat(sprintf("  %s (%d): %s\n", col, length(vals), paste(vals, collapse = " | ")))
  }
}
