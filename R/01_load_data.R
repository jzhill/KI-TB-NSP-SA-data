# Title and Description --------------------------------------------
# 01_load_data.R
# Purpose: Load every source (WHO downloaded in code; committed public files;
#          register tables from the local path or dummy) and save them as one
#          list in data-processed/sa_inputs.qs2
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-12

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(qs2)

source(here("R", "functions_all.R"))

# Register source ----------------------------------------------------

register_ref <- get_register_ref()
message(">>> Register tables: ", register_ref,
        if (register_ref == "dummy-register") " (made-up values; set KI_TB_REGISTER_TABLES to use real tables)")

# Load ------------------------------------------------------------------

sa_inputs <- list(
  register_ref       = register_ref,
  who_estimates      = load_who_estimates(),
  who_estimates_2025 = load_who_estimates_2025(),
  who_notified       = load_who_notified(),
  who_incidence_age  = load_who_incidence_age(),
  gbd_incidence      = load_gbd_incidence(),
  gbd_risks          = load_gbd_risks(),
  census_islands     = load_census_islands(),
  steps              = load_steps(),
  hies_strata        = load_hies_strata(),
  island_lookup      = load_island_lookup(),
  landscape          = read_csv(here("data-raw", "landscape", "data_landscape.csv"), show_col_types = FALSE),
  reg_geography      = read_register("by_geography_year"),
  reg_age_sex        = read_register("by_age_sex_year"),
  reg_trend_child    = read_register("plot_trend_child"),
  reg_trend_bc       = read_register("plot_trend_bc")
)

# Checks ------------------------------------------------------------------

# Every census sheet should map to a standard island name
stopifnot(!any(is.na(sa_inputs$census_islands$island)))

# Save ---------------------------------------------------------------------

qs_save(sa_inputs, here("data-processed", "sa_inputs.qs2"))
message(">>> Saved data-processed/sa_inputs.qs2")
