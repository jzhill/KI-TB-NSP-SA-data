# run_all.R
# Rebuild every SA output. Open KI-TB-NSP-SA-data.Rproj in RStudio, then
# source this file. Register figures use the local tables if
# KI_TB_REGISTER_TABLES is set (see R/04_register.R), otherwise dummy data.

scripts <- c(
  "R/fig_a_incidence.R",   # F-a: notified vs WHO and GBD estimated incidence
  "R/fig_c_risk_factors.R", # F-c: STEPS prevalence and attributable fractions
  "R/annex_c_landscape.R"  # Annex C: data landscape table
)

for (s in scripts) {
  message("\n==== ", s, " ====")
  local(source(here::here(s), local = TRUE))
}
