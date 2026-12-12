# Title and Description --------------------------------------------
# 02_tidy_data.R
# Purpose: Join and derive the analysis tables behind each SA figure, and save
#          them as one list in data-processed/sa_tidy.qs2
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-12

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(qs2)

source(here("R", "functions_all.R"))

sa_inputs <- qs_read(here("data-processed", "sa_inputs.qs2"))

# Settings ------------------------------------------------------------

year_min_incidence <- 2000
year_min_register  <- 2005
cnr_years          <- 2016:2022   # pooled CNR period for F-b (before continuous ACF)
min_island_pop     <- 500         # smaller islands left out of the island panel
census_check       <- c("Aranuka", "Makin")  # implausible persons per household in the census table

# Incidence: notified vs estimated (F-a) -------------------------------

who_pop <- sa_inputs$who_estimates %>% select(year, pop)

incidence_compare <- bind_rows(
  sa_inputs$who_estimates,
  sa_inputs$who_estimates_2025,
  sa_inputs$gbd_incidence,
  sa_inputs$who_notified %>%
    left_join(who_pop, by = "year") %>%
    filter(!is.na(c_newinc)) %>%
    transmute(year, source = "Notified (new and relapse)",
              inc_100k = c_newinc / pop * 1e5, inc_num = c_newinc)
) %>%
  filter(year >= year_min_incidence) %>%
  select(source, year, starts_with("inc_")) %>%
  mutate(source = fct_relevel(source, "Notified (new and relapse)",
                              paste("WHO", who_report_year, "report"), "WHO 2025 report", "GBD 2023"))

# Risk factors (F-c) -----------------------------------------------------------

risk_prevalence <- sa_inputs$steps %>%
  filter(indicator %in% c("current_smoking", "raised_glucose", "obese",
                          "current_drinking", "heavy_episodic_drinking")) %>%
  # suppress error bars where the printed CI is implausible (see data-raw/steps/PROVENANCE.md)
  mutate(lower = if_else(is.na(source_note), lower, NA_real_),
         upper = if_else(is.na(source_note), upper, NA_real_))

who_att <- sa_inputs$who_incidence_age %>%
  filter(sex == "a", risk_factor != "all")
who_inc_att_year <- sa_inputs$who_estimates %>%
  filter(year == unique(who_att$year)) %>%
  pull(inc_num)

risk_attributable <- bind_rows(
  who_att %>%
    transmute(
      risk = recode(risk_factor, alc = "Alcohol use", smk = "Smoking",
                    dia = "Diabetes", und = "Undernutrition"),
      source = paste0("WHO ", who_report_year, " report: % of incident TB, ", year),
      pct = best / who_inc_att_year * 100,
      pct_lo = lo / who_inc_att_year * 100,
      pct_hi = hi / who_inc_att_year * 100
    ),
  sa_inputs$gbd_risks %>%
    filter(year == 2023, rei != "All risk factors") %>%
    transmute(
      risk = recode(rei, "High fasting plasma glucose" = "Diabetes",
                    "High alcohol use" = "Alcohol use", "High body-mass index" = "High BMI"),
      source = "GBD 2023: % of TB deaths, 2023",
      pct = val * 100, pct_lo = lower * 100, pct_hi = upper * 100
    )
)

# Census crowding by island -------------------------------------------------------

census_wide <- sa_inputs$census_islands %>%
  filter(year == 2020) %>%
  select(-year) %>%
  pivot_wider(names_from = indicator, values_from = value) %>%
  # published average household size is rounded, so derive it
  mutate(persons_per_household = persons_in_households / households)

# Subnational CNR (F-b) -------------------------------------------------------------

island_lookup <- sa_inputs$island_lookup

island_counts <- sa_inputs$reg_geography %>%
  filter(geo_level == "island", sex == "total", measure == "cnr_per_100k",
         year %in% cnr_years) %>%
  left_join(island_lookup %>% select(name_variant, island), by = c("geo" = "name_variant")) %>%
  group_by(island) %>%
  summarise(notifications = sum(numerator), pop_years = sum(denominator), .groups = "drop")

# Register islands with no match in data-raw/lookup/island_names.csv
stopifnot(!any(is.na(island_counts$island)))

island_divisions <- island_lookup %>% distinct(island, division_hies, oi_st)

island_cnr <- island_counts %>%
  left_join(island_divisions, by = "island") %>%
  left_join(census_wide, by = "island") %>%
  mutate(cnr = notifications / pop_years * 1e5,
         census_flag = if_else(island %in% census_check, "Census value to check", "Census value")) %>%
  filter(population >= min_island_pop)

division_cnr <- island_counts %>%
  left_join(island_divisions, by = "island") %>%
  group_by(division_hies) %>%
  summarise(notifications = sum(notifications), pop_years = sum(pop_years), .groups = "drop") %>%
  mutate(cnr = notifications / pop_years * 1e5) %>%
  left_join(sa_inputs$hies_strata, by = c("division_hies" = "stratum"))

# Child TB and bacteriological confirmation (F-d) ----------------------------------
# Uses the ST/OI stratum (geo_level "oi_st"). The real by_age_sex_year table has
# no ST/OI stratum yet (KI-TB-epirev idea); until it does, the national series is used.

has_oi_st <- function(d) "geo_level" %in% names(d) && any(d$geo_level == "oi_st")

reg_age <- sa_inputs$reg_age_sex %>% filter(sex == "total", measure == "notifications")
reg_age <- if (has_oi_st(reg_age)) filter(reg_age, geo_level == "oi_st") else mutate(reg_age, geo = "Kiribati (national)")

child_share <- reg_age %>%
  filter(year >= year_min_register, !str_detect(age_group, "not recorded")) %>%
  group_by(year, geo) %>%
  summarise(denominator = sum(numerator), numerator = sum(numerator[child_0_14]), .groups = "drop") %>%
  mutate(pct = numerator / denominator * 100)

reg_bact <- sa_inputs$reg_bact_site %>% filter(sex == "total", site == "all", bact_status == "bc")
reg_bact <- if (has_oi_st(reg_bact)) filter(reg_bact, geo_level == "oi_st") else mutate(reg_bact, geo = "Kiribati (national)")

bact_share <- reg_bact %>%
  filter(year >= year_min_register) %>%
  group_by(year, geo) %>%
  summarise(numerator = sum(numerator), denominator = sum(denominator), .groups = "drop") %>%
  mutate(pct = numerator / denominator * 100)

who_child_share <- sa_inputs$who_incidence_age %>%
  filter(sex == "a", risk_factor == "all", age_group %in% c("0-14", "15plus")) %>%
  summarise(year = first(year), pct = best[age_group == "0-14"] / sum(best) * 100)

# Save ---------------------------------------------------------------------------------

sa_tidy <- list(
  register_ref      = sa_inputs$register_ref,
  cnr_years         = cnr_years,
  min_island_pop    = min_island_pop,
  incidence_compare = incidence_compare,
  risk_prevalence   = risk_prevalence,
  risk_attributable = risk_attributable,
  island_cnr        = island_cnr,
  division_cnr      = division_cnr,
  child_share       = child_share,
  bact_share        = bact_share,
  who_child_share   = who_child_share,
  landscape         = sa_inputs$landscape
)

qs_save(sa_tidy, here("data-processed", "sa_tidy.qs2"))
message(">>> Saved data-processed/sa_tidy.qs2")
