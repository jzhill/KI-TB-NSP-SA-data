# Title and Description --------------------------------------------
# 03_run_outputs.R
# Console runner for the SA integrated outputs
# Purpose: Build every output from data-processed/sa_tidy.qs2, overwriting the
#          last run: main figures (outputs/figures/, PNG + PDF, data as CSV in
#          outputs/tables/), WHO data figures (outputs/explore-who/) and the
#          interactive figure package (outputs/package/, needs Quarto).
#          outputs/README.md records the data inputs
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-13

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(qs2)
library(knitr)

source(here("R", "functions_all.R"))
source(here("R", "03_output_functions.R"))

# Setup Environment --------------------------------------------

sa_tidy <- qs_read(here("data-processed", "sa_tidy.qs2"))

outputs_dir <- here("outputs", "figures")
tables_dir  <- here("outputs", "tables")
who_dir     <- here("outputs", "explore-who")
package_dir <- here("outputs", "package")
unlink(c(outputs_dir, tables_dir, who_dir, package_dir), recursive = TRUE)
walk(c(outputs_dir, tables_dir, file.path(who_dir, "tables"), package_dir), dir.create, recursive = TRUE)

caption_register <- caption_for_register(sa_tidy$register_ref)

save_plot_png_pdf <- function(p, name, width, height) {
  ggsave(file.path(outputs_dir, paste0(name, ".png")), p,
         width = width, height = height, units = "cm", dpi = 300, bg = "white")
  ggsave(file.path(outputs_dir, paste0(name, ".pdf")), p,
         width = width, height = height, units = "cm")
}

message(">>> Starting SA outputs, register tables: ", sa_tidy$register_ref)

# F-a Notified vs estimated incidence ------------------------------
message("-> F-a incidence")

save_plot_png_pdf(plot_incidence_compare(sa_tidy$incidence_compare),
                  "fig_a_incidence_notified_vs_estimates", width = 17, height = 11)
write_csv(sa_tidy$incidence_compare, file.path(tables_dir, "fig_a_incidence_notified_vs_estimates.csv"), na = "")
write_csv(build_incidence_key_years(sa_tidy$incidence_compare), file.path(tables_dir, "fig_a_key_years.csv"))

# F-b Subnational CNR -----------------------------------------------
message("-> F-b subnational CNR (register: ", sa_tidy$register_ref, ")")

save_plot_png_pdf(plot_subnational(sa_tidy$island_cnr, sa_tidy$division_cnr, sa_tidy$cnr_years,
                                   sa_tidy$min_island_pop, caption_register),
                  "fig_b_subnational_cnr_crowding_expenditure", width = 34, height = 13)
write_csv(sa_tidy$island_cnr, file.path(tables_dir, "fig_b_island_cnr.csv"), na = "")
write_csv(sa_tidy$division_cnr, file.path(tables_dir, "fig_b_division_cnr.csv"), na = "")

# F-c Risk factors -------------------------------------------------------
message("-> F-c risk factors")

save_plot_png_pdf(plot_risk_factors(sa_tidy$risk_prevalence, sa_tidy$risk_attributable, sa_tidy$undernourishment_year),
                  "fig_c_risk_factors", width = 24, height = 11)
write_csv(sa_tidy$risk_prevalence, file.path(tables_dir, "fig_c_risk_prevalence.csv"), na = "")
write_csv(sa_tidy$risk_attributable %>% mutate(across(starts_with("pct"), ~ round(.x, 1))),
          file.path(tables_dir, "fig_c_attributable_shares.csv"), na = "")

# F-d Child TB and confirmation -------------------------------------------
message("-> F-d child TB and bacteriological confirmation")

save_plot_png_pdf(plot_child_bact(sa_tidy$child_share, sa_tidy$bact_share,
                                  sa_tidy$who_child_share, caption_register),
                  "fig_d_child_bact_st_oi", width = 24, height = 11)
write_csv(sa_tidy$child_share, file.path(tables_dir, "fig_d_child_share.csv"))
write_csv(sa_tidy$bact_share, file.path(tables_dir, "fig_d_bact_share.csv"))

# Figures that combine sources ---------------------------------------------
message("-> Figures combining sources")

save_plot_png_pdf(plot_reg_who(sa_tidy$reg_who_compare, caption_register),
                  "fig_register_vs_who", width = 30, height = 10)
write_csv(sa_tidy$reg_who_compare, file.path(tables_dir, "fig_register_vs_who.csv"), na = "")

save_plot_png_pdf(plot_age_estimates(sa_tidy$age_gbd_compare, sa_tidy$age_who_compare, caption_register),
                  "fig_age_notified_vs_estimates", width = 20, height = 18)
write_csv(sa_tidy$age_gbd_compare, file.path(tables_dir, "fig_age_notified_vs_gbd.csv"), na = "")
write_csv(sa_tidy$age_who_compare, file.path(tables_dir, "fig_age_notified_vs_who.csv"), na = "")

save_plot_png_pdf(plot_who_programme(sa_tidy$who_programme),
                  "fig_who_programme_counts", width = 26, height = 14)
write_csv(sa_tidy$who_programme, file.path(tables_dir, "fig_who_programme_counts.csv"), na = "")

save_plot_png_pdf(plot_monthly_register(sa_tidy$reg_monthly, caption_register),
                  "fig_monthly_register", width = 26, height = 20)
write_csv(sa_tidy$reg_monthly, file.path(tables_dir, "fig_monthly_register.csv"), na = "")

save_plot_png_pdf(plot_diabetes_age(sa_tidy$diabetes_gbd, sa_tidy$diabetes_who),
                  "fig_diabetes_age_gbd_who", width = 26, height = 11)
write_csv(sa_tidy$diabetes_gbd, file.path(tables_dir, "fig_diabetes_age_gbd.csv"), na = "")
write_csv(sa_tidy$diabetes_who, file.path(tables_dir, "fig_diabetes_who.csv"), na = "")

# Annex C Data landscape -----------------------------------------------------
message("-> Annex C data landscape")

writeLines(c(
  "# Annex C. Data landscape: sources available for TB planning in Kiribati",
  "",
  paste0("Generated from data-raw/landscape/data_landscape.csv on ", Sys.Date(), "."),
  "",
  kable(build_landscape_table(sa_tidy$landscape), format = "pipe")
), file.path(tables_dir, "annex_c_data_landscape.md"))

# WHO data figures (package section 2) ---------------------------------------
message("-> WHO data figures")

# Build table, save figure (PNG) and companion CSV
save_who <- function(id, build_fn, plot_fn, width = 24, height = 12) {
  d <- build_fn(sa_tidy$who_explore)
  ggsave(file.path(who_dir, paste0(id, ".png")), plot_fn(d),
         width = width, height = height, units = "cm", dpi = 200, bg = "white")
  write_csv(d, file.path(who_dir, "tables", paste0(id, ".csv")), na = "")
}

save_who("x01_xpert_tests",      build_x_xpert,        plot_x_xpert,        26, 11)
save_who("x02_rr_testing",       build_x_rr_testing,   plot_x_rr_testing,   22, 11)
save_who("x03_contact_cascade",  build_x_contacts,     plot_x_contacts,     28, 14)
save_who("x04_screening_yield",  build_x_screen_yield, plot_x_screen_yield, 22, 9)
save_who("x05_tpt_groups",       build_x_tpt,          plot_x_tpt,          22, 12)
save_who("x06_child_age_bands",  build_x_child,        plot_x_child,        26, 11)
save_who("x07_age_sex_gap",      build_x_age_gap,      plot_x_age_gap,      22, 13)
save_who("x08_diagnostic_basis", build_x_dx_basis,     plot_x_dx_basis,     24, 12)
save_who("x09_relapse_basis",    build_x_relapse,      plot_x_relapse,      22, 11)
save_who("x10_outcomes_deaths",  build_x_outcomes,     plot_x_outcomes,     26, 12)
save_who("x11_who_cdr_anchor",   build_x_cdr,          plot_x_cdr,          24, 10)
save_who("x12_hiv_testing",      build_x_hiv,          plot_x_hiv,          22, 11)
save_who("x13_reporting_grid",   build_x_reporting,    plot_x_reporting,    22, 18)
save_who("x14_funding",          build_x_funding,      plot_x_funding,      22, 12)
save_who("x15_pacific_peers",    build_x_peers,        plot_x_peers,        24, 20)
save_who("x16_lab_capacity",     build_x_lab_capacity, plot_x_lab_capacity, 24, 11)

# Interactive figure package ----------------------------------------------------
message("-> Figure package (Quarto)")

qmd <- here("quarto", "ki_tb_figure_package.qmd")
status <- system2("quarto", c("render", shQuote(qmd), "--output-dir", shQuote(package_dir)))
stopifnot(status == 0)
unlink(here("quarto", "ki_tb_figure_package_files"), recursive = TRUE)

writeLines(build_outputs_note(), here("outputs", "README.md"))
message(">>> Done: outputs/ (inputs in outputs/README.md)")
