# Title and Description --------------------------------------------
# 04_make_dummy_register.R (auxiliary, not a numbered pipeline step)
# Purpose: Build DUMMY versions of the KI-TB-epirev aggregate tables in
#          data-raw/dummy-register/, in the same long format:
#          year, geo_level, geo, sex, age_group, [strata], measure,
#          numerator, denominator, value, notes
#          All values are random and made up, so the pipeline runs without the
#          real (local-only) tables. Category labels follow the tables README;
#          align them with the output of 04_check_register_schema.R.
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-12

# Packages --------------------------------------------------------
library(here)
library(tidyverse)

source(here("R", "functions_all.R"))

set.seed(20261212)

out_dir    <- here("data-raw", "dummy-register")
years      <- 1998:2024
dummy_note <- "DUMMY: made-up values"
urban      <- c("South Tarawa", "Betio")

# Islands and 2020 populations -------------------------------------

islands <- load_census_islands() %>%
  filter(indicator == "population", year == 2020) %>%
  select(geo = island, pop2020 = value)

# Island notifications and population -------------------------------

geo_island <- islands %>%
  expand_grid(year = years) %>%
  mutate(
    geo_level   = "island",
    denominator = round(pop2020 * 1.018^(year - 2020)),
    base_cnr    = if_else(geo %in% urban, 450, 250) * exp(rnorm(n(), 0, 0.15)),
    acf         = if_else(year >= acf_start_year, 1.4, 1),
    numerator   = rpois(n(), denominator * base_cnr * acf / 1e5)
  )

geo_oi_st <- geo_island %>%
  mutate(geo = if_else(geo %in% urban, "South Tarawa", "Outer Islands"), geo_level = "oi_st") %>%
  group_by(year, geo_level, geo) %>%
  summarise(numerator = sum(numerator), denominator = sum(denominator), .groups = "drop")

# by_geography_year --------------------------------------------------

by_geo <- bind_rows(select(geo_island, year, geo_level, geo, numerator, denominator), geo_oi_st) %>%
  mutate(sex = "total", age_group = "all")

by_geography_year <- bind_rows(
  by_geo %>% mutate(measure = "notifications", denominator = NA_real_, value = numerator),
  by_geo %>% mutate(measure = "cnr_per_100k", value = round(numerator / denominator * 1e5, 1))
) %>%
  mutate(notes = dummy_note) %>%
  select(year, geo_level, geo, sex, age_group, measure, numerator, denominator, value, notes) %>%
  arrange(geo_level, geo, year, measure)

# by_age_sex_year (with the ST/OI stratum F-d needs) -----------------

age_groups <- c("0-4", "5-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65+")
age_wt     <- c(0.09, 0.15, 0.20, 0.17, 0.13, 0.11, 0.09, 0.06)

by_age_sex_year <- geo_oi_st %>%
  expand_grid(age_group = age_groups) %>%
  mutate(wt = age_wt[match(age_group, age_groups)]) %>%
  group_by(year, geo) %>%
  mutate(numerator = as.numeric(rmultinom(1, first(numerator), wt)[, 1])) %>%
  ungroup() %>%
  mutate(geo_level = "oi_st", sex = "total",
         child_0_14 = age_group %in% c("0-4", "5-14"),
         measure = "notifications", denominator = NA_real_, value = numerator,
         notes = dummy_note) %>%
  select(year, geo_level, geo, sex, age_group, child_0_14, measure, numerator, denominator, value, notes)

# by_bact_site_year (ST/OI) --------------------------------------------

by_bact_site_year <- geo_oi_st %>%
  mutate(p_bc = plogis(-0.6 + 0.05 * (year - 1998) + if_else(geo == "Outer Islands", 0.3, 0) +
                         rnorm(n(), 0, 0.2)),
         bc = rbinom(n(), numerator, p_bc)) %>%
  transmute(year, geo, all = numerator, bc, cd = numerator - bc) %>%
  pivot_longer(c(bc, cd), names_to = "bact_status", values_to = "numerator") %>%
  mutate(geo_level = "oi_st", sex = "total", age_group = "all", site = "all",
         measure = "pct_of_notifications", denominator = all,
         value = round(numerator / denominator * 100, 1), notes = dummy_note) %>%
  select(year, geo_level, geo, sex, age_group, bact_status, site, measure, numerator, denominator, value, notes)

# Write --------------------------------------------------------------------

write_csv(by_geography_year, file.path(out_dir, "by_geography_year.csv"), na = "")
write_csv(by_age_sex_year, file.path(out_dir, "by_age_sex_year.csv"), na = "")
write_csv(by_bact_site_year, file.path(out_dir, "by_bact_site_year.csv"), na = "")
message("Dummy register tables written to data-raw/dummy-register/")
