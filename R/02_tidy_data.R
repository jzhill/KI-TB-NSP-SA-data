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

# Integration figures (I1-I4) ------------------------------------------------------
# Register tables carry all registered cases (every case type) unless stated

acf_pre_years <- 2019:2022   # before continuous PEARL ACF
acf_on_years  <- 2023:2024   # ACF years with complete register data

## I1 Island and village CNR before and during ACF, and distance ----

# Great-circle distance (km) from South Tarawa
dist_km <- function(lat, lon, lat0, lon0) {
  rad <- pi / 180
  6371 * acos(pmin(1, sin(lat * rad) * sin(lat0 * rad) +
                     cos(lat * rad) * cos(lat0 * rad) * cos((lon - lon0) * rad)))
}
st_coord <- filter(sa_inputs$island_coords, island == "South Tarawa")

island_distance <- sa_inputs$island_coords %>%
  mutate(distance_km = dist_km(lat, lon, st_coord$lat, st_coord$lon)) %>%
  select(island, distance_km)

acf_change <- sa_inputs$reg_geography %>%
  filter(geo_level %in% c("island", "village"), sex == "total", measure == "cnr_per_100k",
         year %in% c(acf_pre_years, acf_on_years)) %>%
  mutate(period = if_else(year %in% acf_on_years, "acf", "pre")) %>%
  group_by(geo_level, geo, period) %>%
  summarise(n = sum(numerator), pop = mean(denominator), py = sum(denominator), .groups = "drop") %>%
  mutate(cnr = n / py * 1e5) %>%
  pivot_wider(names_from = period, values_from = c(n, pop, py, cnr)) %>%
  left_join(island_lookup %>% select(name_variant, island), by = c("geo" = "name_variant")) %>%
  mutate(island = if_else(geo_level == "village", NA_character_, island),
         name = if_else(geo_level == "village", str_to_title(geo), island)) %>%
  left_join(island_divisions %>% select(island, division_hies), by = "island") %>%
  mutate(group = case_when(geo_level == "village" ~ "South Tarawa villages",
                           island == "South Tarawa" ~ "South Tarawa villages",
                           TRUE ~ paste0(str_to_title(division_hies), " (outer islands)")),
         name = if_else(island %in% "South Tarawa", "South Tarawa (all)", name),
         ratio = cnr_acf / cnr_pre) %>%
  left_join(island_distance, by = "island") %>%
  filter(pop_pre >= min_island_pop)

## I2 Register vs WHO: the same quantities from two sources ----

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

## I3 ACF timeline: monthly register counts and WHO programme counts ----

# Months after the last register entry are zero-filled in the source table
last_month <- max(sa_inputs$reg_monthly$month_date[sa_inputs$reg_monthly$n > 0])

acf_monthly <- sa_inputs$reg_monthly %>%
  filter(month_date >= as.Date("2018-01-01"), month_date <= last_month) %>%
  arrange(month_date) %>%
  mutate(roll12 = slider_mean(n, 12))

acf_programme <- full_join(
  sa_inputs$who_explore$contact_tpt %>%
    filter(iso3 == "KIR") %>%
    select(year, `Cases found by screening` = newinc_from_screen,
           `Household contacts screened` = newinc_con_screen,
           `People started on short TPT` = prevtx_short_rifamycin),
  sa_inputs$who_explore$labs %>%
    filter(iso3 == "KIR") %>%
    select(year, `Xpert tests performed` = m_wrd_tests_performed),
  by = "year"
) %>%
  filter(year >= 2018) %>%
  pivot_longer(-year, names_to = "indicator", values_to = "value") %>%
  filter(!is.na(value)) %>%
  mutate(date = as.Date(paste0(year, "-07-01")))

## I4 Notified vs GBD-estimated incidence by age, and risks by age ----

age_broad <- tibble(
  age = c("0-4", "5-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65+",
          "<5 years", "5-9 years", "10-14 years", "15-19 years", "20-54 years", "55+ years"),
  age_broad = c("0-14", "0-14", "15-54", "15-54", "15-54", "15-54", "55+", "55+",
                "0-14", "0-14", "0-14", "15-54", "15-54", "55+")
)

age_gbd_compare <- reg_nat(sa_inputs$reg_age_sex) %>%
  inner_join(age_broad, by = c("age_group" = "age")) %>%
  group_by(year, age_broad) %>%
  summarise(notified = sum(value), .groups = "drop") %>%
  inner_join(sa_inputs$gbd_incidence_age %>%
               inner_join(age_broad, by = "age") %>%
               group_by(year, age_broad) %>%
               summarise(gbd = sum(val), gbd_lo = sum(lower), gbd_hi = sum(upper), .groups = "drop"),
             by = c("year", "age_broad")) %>%
  mutate(ratio = notified / gbd)

gbd_risks_age <- sa_inputs$gbd_risks_age %>%
  filter(rei %in% c("High fasting plasma glucose", "High body-mass index")) %>%
  mutate(rei = recode(rei, "High fasting plasma glucose" = "Diabetes (high fasting glucose)",
                      "High body-mass index" = "High BMI"),
         age = str_remove(age, " years"))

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
  acf_change        = acf_change,
  acf_years         = list(pre = acf_pre_years, acf = acf_on_years),
  reg_who_compare   = reg_who_compare,
  acf_monthly       = acf_monthly,
  acf_programme     = acf_programme,
  age_gbd_compare   = age_gbd_compare,
  gbd_risks_age     = gbd_risks_age
)

qs_save(sa_tidy, here("data-processed", "sa_tidy.qs2"))
message(">>> Saved data-processed/sa_tidy.qs2")
