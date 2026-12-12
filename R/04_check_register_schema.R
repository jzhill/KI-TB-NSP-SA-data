# Title and Description --------------------------------------------
# 04_check_register_schema.R (auxiliary; run locally only)
# Purpose: Print the structure of the real register tables: column names,
#          year range, and the distinct labels of each category column.
#          Prints NO counts, rates or other numbers, so the console output can
#          be shared with Claude to align the code and dummy tables (D-006).
# Needs KI_TB_REGISTER_TABLES set in .Renviron (see README)
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-12

# Packages --------------------------------------------------------
library(here)
library(tidyverse)

source(here("R", "functions_all.R"))

stopifnot(get_register_ref() != "dummy-register")

# Tables to describe ------------------------------------------------

tables <- c("notifications_by_year", "by_geography_year", "by_age_sex_year",
            "by_bact_site_year", "plot_trend_child", "plot_trend_bc")

# Print structure ---------------------------------------------------

walk(tables, ~{
  d <- read_register(.x)
  cat("\n##", .x, "\nColumns:", paste(names(d), collapse = ", "), "\n")
  if ("year" %in% names(d)) cat("Year range:", paste(range(d$year, na.rm = TRUE), collapse = "-"), "\n")
  d %>%
    select(where(~ !is.numeric(.x)), -any_of("notes")) %>%
    iwalk(~ cat(sprintf("  %s (%d): %s\n", .y, n_distinct(.x),
                        paste(sort(unique(as.character(.x))), collapse = " | "))))
})
