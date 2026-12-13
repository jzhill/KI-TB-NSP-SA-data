# Title and Description --------------------------------------------
# 03_run_explore_who.R
# Console runner for the exploratory WHO gallery
# Purpose: Download the WHO Global TB database files (Kiribati and Pacific
#          peers), build the candidate figures X01-X16 and save them to
#          outputs/explore-who/ (overwritten each run) with a companion CSV for each in tables/.
#          WHO public data only (no register data), independent of 01-03
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-13

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(qs2)

source(here("R", "functions_all.R"))
source(here("R", "03_output_functions.R"))
source(here("R", "03_explore_who_functions.R"))

# Setup Environment --------------------------------------------

who_explore <- load_who_explore()
qs_save(who_explore, here("data-processed", "who_explore.qs2"))

outputs_dir <- here("outputs", "explore-who")
tables_dir  <- file.path(outputs_dir, "tables")
unlink(outputs_dir, recursive = TRUE)
dir.create(tables_dir, recursive = TRUE)

# Build table, save figure (PNG) and companion CSV
save_explore <- function(id, build_fn, plot_fn, width = 24, height = 12) {
  message("-> ", id)
  d <- build_fn(who_explore)
  ggsave(file.path(outputs_dir, paste0(id, ".png")), plot_fn(d),
         width = width, height = height, units = "cm", dpi = 200, bg = "white")
  write_csv(d, file.path(tables_dir, paste0(id, ".csv")), na = "")
}

# Figures ------------------------------------------------------------

save_explore("x01_xpert_tests",          build_x_xpert,        plot_x_xpert,        26, 11)
save_explore("x02_rr_testing",           build_x_rr_testing,   plot_x_rr_testing,   22, 11)
save_explore("x03_contact_cascade",      build_x_contacts,     plot_x_contacts,     28, 14)
save_explore("x04_screening_yield",      build_x_screen_yield, plot_x_screen_yield, 22, 9)
save_explore("x05_tpt_groups",           build_x_tpt,          plot_x_tpt,          22, 12)
save_explore("x06_child_age_bands",      build_x_child,        plot_x_child,        26, 11)
save_explore("x07_age_sex_gap",          build_x_age_gap,      plot_x_age_gap,      22, 13)
save_explore("x08_diagnostic_basis",     build_x_dx_basis,     plot_x_dx_basis,     24, 12)
save_explore("x09_relapse_basis",        build_x_relapse,      plot_x_relapse,      22, 11)
save_explore("x10_outcomes_deaths",      build_x_outcomes,     plot_x_outcomes,     26, 12)
save_explore("x11_who_cdr_anchor",       build_x_cdr,          plot_x_cdr,          24, 10)
save_explore("x12_hiv_testing",          build_x_hiv,          plot_x_hiv,          22, 11)
save_explore("x13_reporting_grid",       build_x_reporting,    plot_x_reporting,    22, 18)
save_explore("x14_funding",              build_x_funding,      plot_x_funding,      22, 12)
save_explore("x15_pacific_peers",        build_x_peers,        plot_x_peers,        24, 20)
save_explore("x16_lab_capacity",         build_x_lab_capacity, plot_x_lab_capacity, 24, 11)

writeLines(build_outputs_note(), here("outputs", "README.md"))
message(">>> Done: ", outputs_dir)
