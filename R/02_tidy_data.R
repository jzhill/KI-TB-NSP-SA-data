# Title and Description --------------------------------------------
# 02_tidy_data.R
# Purpose: Join and derive the analysis tables behind each SA figure, and save
#          them as one list in data-processed/sa_tidy.qs2
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-13

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(qs2)

source(here("R", "functions_all.R"))

sa_inputs <- qs_read(here("data-processed", "sa_inputs.qs2"))

# Trailing mean over k values (NA until k values are available)
slider_mean <- function(x, k) as.numeric(stats::filter(x, rep(1 / k, k), sides = 1))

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

undernourishment_year <- max(sa_inputs$undernourishment$year)

risk_prevalence <- sa_inputs$steps %>%
  filter(indicator %in% c("current_smoking", "raised_glucose", "obese", "current_drinking")) %>%
  # suppress error bars where the printed CI is implausible (see data-raw/steps/PROVENANCE.md)
  mutate(lower = if_else(is.na(source_note), lower, NA_real_),
         upper = if_else(is.na(source_note), upper, NA_real_)) %>%
  # FAO undernourishment (whole population) stands in for undernutrition: STEPS has no underweight measure
  bind_rows(sa_inputs$undernourishment %>%
              filter(year == undernourishment_year) %>%
              transmute(indicator = "undernourishment", sex = "both", value))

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

# The register's island "south tarawa" includes Betio, so the census Betio
# counts are added to South Tarawa; ratios are re-derived from the sums
census_wide <- sa_inputs$census_islands %>%
  filter(year == 2020,
         indicator %in% c("population", "land_km2", "households", "persons_in_households")) %>%
  mutate(island = if_else(island == "Betio", "South Tarawa", island)) %>%
  group_by(island, indicator) %>%
  summarise(value = sum(value), .groups = "drop") %>%
  pivot_wider(names_from = indicator, values_from = value) %>%
  # published average household size is rounded, so derive it
  mutate(persons_per_household = persons_in_households / households,
         density_per_km2 = population / land_km2)

# Subnational CNR (F-b) -------------------------------------------------------------

island_lookup <- sa_inputs$island_lookup

island_counts <- sa_inputs$reg_geography %>%
  filter(geo_level == "island", sex == "total", measure == "cnr_per_100k",
         year %in% cnr_years) %>%
  left_join(island_lookup %>% select(name_variant, island), by = c("geo" = "name_variant")) %>%
  mutate(island = if_else(island == "Betio", "South Tarawa", island)) %>%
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
# KI-TB-epirev plot_trend_* tables: national, ST and OI; prop is a 0-1 fraction of
# all notifications that year (ST/OI: those with classified geography).
# The ST/OI child table is ages 0-9, so the national 0-14 share is added from
# by_age_sex_year for comparison with the WHO 0-14 estimate (its "notifications"
# rows carry the count in value, with numerator empty).

trend_share <- function(d) {
  d %>%
    filter(year >= year_min_register) %>%
    transmute(year, geo = geo_label, numerator = n, denominator = total, pct = prop * 100)
}

child_share <- bind_rows(
  trend_share(sa_inputs$reg_trend_child) %>% mutate(age = "0-9"),
  sa_inputs$reg_age_sex %>%
    filter(sex == "total", measure == "notifications", year >= year_min_register) %>%
    group_by(year) %>%
    summarise(denominator = sum(value), numerator = sum(value[child_0_14 %in% TRUE]),
              .groups = "drop") %>%
    mutate(geo = "National", age = "0-14", pct = numerator / denominator * 100)
)

bact_share <- trend_share(sa_inputs$reg_trend_bc)

who_child_share <- sa_inputs$who_incidence_age %>%
  filter(sex == "a", risk_factor == "all", age_group %in% c("0-14", "15plus")) %>%
  summarise(year = first(year), pct = best[age_group == "0-14"] / sum(best) * 100)

# Integration figures ------------------------------------------------------------
# Register tables carry all registered cases (every case type) unless stated

## Register vs WHO: the same quantities from two sources ----

reg_nat <- function(d, ...) d %>% filter(sex == "total", measure == "notifications", ...)

reg_who_compare <- bind_rows(
  reg_nat(sa_inputs$reg_case_type, case_type %in% c("new", "relapse")) %>%
    group_by(year) %>% summarise(register = sum(value)) %>% mutate(indicator = "New and relapse"),
  reg_nat(sa_inputs$reg_age_sex, child_0_14 %in% TRUE) %>%
    group_by(year) %>% summarise(register = sum(value)) %>% mutate(indicator = "Children 0-14"),
  reg_nat(sa_inputs$reg_bact_site, bact_status == "bc", site == "ptb") %>%
    transmute(year, register = value, indicator = "Pulmonary, bact-confirmed"),
  reg_nat(sa_inputs$reg_bact_site, bact_status == "all", site == "eptb") %>%
    transmute(year, register = value, indicator = "Extrapulmonary"),
  reg_nat(sa_inputs$reg_case_type, case_type == "relapse") %>%
    transmute(year, register = value, indicator = "Relapse")
) %>%
  left_join(
    sa_inputs$who_notified %>%
      transmute(year,
                `New and relapse` = c_newinc,
                `Children 0-14` = coalesce(newrel_m014, newrel_m04 + newrel_m514) + coalesce(newrel_f014, newrel_f04 + newrel_f514),
                `Pulmonary, bact-confirmed` = coalesce(new_labconf, pulm_labconf_new) + coalesce(ret_rel_labconf, pulm_labconf_rec, 0),
                `Extrapulmonary` = coalesce(new_ep, ep_newinc) + coalesce(ret_rel_ep, 0),
                Relapse = ret_rel_labconf + ret_rel_clindx + ret_rel_ep) %>%
      pivot_longer(-year, names_to = "indicator", values_to = "who"),
    by = c("year", "indicator")
  ) %>%
  filter(year >= 2013) %>%
  mutate(indicator = factor(indicator, c("New and relapse", "Children 0-14", "Pulmonary, bact-confirmed",
                                         "Extrapulmonary", "Relapse")),
         diff_pct = (register - who) / who * 100)

## Monthly registrations ----

# Months after the last register entry are zero-filled in the source table
last_month <- max(sa_inputs$reg_monthly$month_date[sa_inputs$reg_monthly$n > 0])

reg_monthly <- sa_inputs$reg_monthly %>%
  filter(month_date >= as.Date("2016-01-01"), month_date <= last_month) %>%
  arrange(month_date) %>%
  mutate(roll12 = slider_mean(n, 12),
         year = as.integer(format(month_date, "%Y")),
         month = factor(month.abb[as.integer(format(month_date, "%m"))], month.abb))

## WHO programme counts, with the year WHO began collecting each ----
# first_year_collected: first year any country reported the variable in the
# global files (2026 round, checked 2026-12-13)

who_programme_vars <- tribble(
  ~indicator,                                     ~dataset,      ~variable,                ~first_year_collected,
  "Cases found through screening",                "contact_tpt", "newinc_from_screen",     2023,
  "Household contacts evaluated",                 "contact_tpt", "newinc_con_screen",      2019,
  "People started on short (rifamycin) TPT",      "contact_tpt", "prevtx_short_rifamycin", 2018,
  "Rapid molecular (Xpert) tests performed",      "labs",        "m_wrd_tests_performed",  2021
)

who_programme <- who_programme_vars %>%
  pmap_dfr(function(indicator, dataset, variable, first_year_collected) {
    d <- sa_inputs$who_explore[[dataset]]
    tibble(year = seq(2018, max(d$year))) %>%
      left_join(d %>% filter(iso3 == "KIR") %>% select(year, value = all_of(variable)), by = "year") %>%
      mutate(indicator = indicator, first_year_collected = first_year_collected,
             status = case_when(year < first_year_collected ~ "Not collected by WHO",
                                is.na(value) ~ "Not reported",
                                TRUE ~ "Reported"))
  }) %>%
  mutate(indicator = factor(indicator, who_programme_vars$indicator))

## Notified vs estimated incidence by age: GBD and WHO ----

age_broad <- tibble(
  age = c("0-4", "5-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65+", "65plus",
          "<5 years", "5-9 years", "10-14 years", "15-19 years", "20-54 years", "55+ years"),
  age_broad = c("0-14", "0-14", "15-54", "15-54", "15-54", "15-54", "55+", "55+", "55+",
                "0-14", "0-14", "0-14", "15-54", "15-54", "55+")
)

reg_age_broad <- reg_nat(sa_inputs$reg_age_sex) %>%
  inner_join(age_broad, by = c("age_group" = "age")) %>%
  group_by(year, age_broad) %>%
  summarise(notified = sum(value), .groups = "drop")

age_gbd_compare <- reg_age_broad %>%
  inner_join(sa_inputs$gbd_incidence_age %>%
               inner_join(age_broad, by = "age") %>%
               group_by(year, age_broad) %>%
               summarise(gbd = sum(val), gbd_lo = sum(lower), gbd_hi = sum(upper), .groups = "drop"),
             by = c("year", "age_broad")) %>%
  mutate(ratio = notified / gbd)

# WHO age-specific estimates against notifications.
# Notified: register where it covers the year, otherwise as reported to WHO
who_notified_age <- sa_inputs$who_notified %>%
  transmute(year,
            `0-14` = coalesce(newrel_m014, newrel_m04 + newrel_m514) + coalesce(newrel_f014, newrel_f04 + newrel_f514),
            `15-54` = newrel_m1524 + newrel_m2534 + newrel_m3544 + newrel_m4554 +
              newrel_f1524 + newrel_f2534 + newrel_f3544 + newrel_f4554,
            `55+` = newrel_m5564 + newrel_m65 + newrel_f5564 + newrel_f65) %>%
  pivot_longer(-year, names_to = "age_broad", values_to = "who_reported")

# 2025 round: every year 2000-2024 (disaggregation output); current round:
# latest year only
age_who_compare <- bind_rows(
  sa_inputs$who_incidence_age_series_2025 %>% mutate(round = "WHO 2025 report"),
  sa_inputs$who_incidence_age %>%
    filter(sex == "a", risk_factor == "all") %>%
    select(year, age_group, best, lo, hi) %>%
    mutate(round = paste("WHO", who_report_year, "report"))
) %>%
  inner_join(age_broad, by = c("age_group" = "age")) %>%
  group_by(round, year, age_broad) %>%
  summarise(who = sum(best), who_lo = sum(lo), who_hi = sum(hi), .groups = "drop") %>%
  left_join(reg_age_broad %>% rename(register = notified), by = c("year", "age_broad")) %>%
  left_join(who_notified_age, by = c("year", "age_broad")) %>%
  mutate(notified = coalesce(register, who_reported),
         notified_source = if_else(is.na(register), "as reported to WHO", "NTP register"),
         ratio = notified / who) %>%
  filter(!is.na(ratio))

## Diabetes and TB by age: GBD against WHO ----

diabetes_gbd <- sa_inputs$gbd_risks_age %>%
  filter(rei == "High fasting plasma glucose", year >= 2000) %>%
  mutate(age = str_remove(age, " years"))

# WHO diabetes-attributable cases are for ages 18+; the nearest published
# incidence denominator is 15+
diabetes_who <- bind_rows(sa_inputs$who_incidence_age_2025 %>% mutate(round = "WHO 2025 report"),
                          sa_inputs$who_incidence_age %>% mutate(round = paste("WHO", who_report_year, "report"))) %>%
  filter(sex == "a", (risk_factor == "dia" & age_group == "18plus") | (risk_factor == "all" & age_group == "15plus")) %>%
  group_by(round, year) %>%
  summarise(attributable = best[risk_factor == "dia"], att_lo = lo[risk_factor == "dia"], att_hi = hi[risk_factor == "dia"],
            inc_15plus = best[risk_factor == "all"], .groups = "drop") %>%
  mutate(pct = attributable / inc_15plus * 100, pct_lo = att_lo / inc_15plus * 100, pct_hi = att_hi / inc_15plus * 100)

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
  landscape         = sa_inputs$landscape,
  reg_who_compare   = reg_who_compare,
  reg_monthly       = reg_monthly,
  who_programme     = who_programme,
  age_gbd_compare   = age_gbd_compare,
  age_who_compare   = age_who_compare,
  diabetes_gbd      = diabetes_gbd,
  diabetes_who      = diabetes_who,
  undernourishment_year = undernourishment_year,
  who_explore       = sa_inputs$who_explore
)

qs_save(sa_tidy, here("data-processed", "sa_tidy.qs2"))
message(">>> Saved data-processed/sa_tidy.qs2")
