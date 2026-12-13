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
# Last modified: 2026-12-13

# Packages --------------------------------------------------------
library(here)
library(tidyverse)

source(here("R", "functions_all.R"))

set.seed(20261212)

out_dir    <- here("data-raw", "dummy-register")
years      <- 1998:2024
dummy_note <- "DUMMY: made-up values"
urban      <- "south tarawa"

# Islands and 2020 populations -------------------------------------

# Register island "south tarawa" includes Betio; labels are lower case
islands <- load_census_islands() %>%
  filter(indicator == "population", year == 2020) %>%
  mutate(geo = str_to_lower(if_else(island == "Betio", "South Tarawa", island))) %>%
  group_by(geo) %>%
  summarise(pop2020 = sum(value), .groups = "drop")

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

# South Tarawa villages (register village level, South Tarawa only): split the
# South Tarawa counts and population by fixed made-up shares
villages <- c("betio", "bairiki", "nanikai", "teaoraereke", "antebuka", "ambo", "banraeaba",
              "eita", "tangintebu", "taborio", "abarao", "bikenibeu", "bonriki", "temaiku",
              "tanaea", "ananau causeway")
village_wt <- c(0.30, 0.05, 0.03, 0.06, 0.03, 0.04, 0.04, 0.07, 0.02, 0.03, 0.03, 0.12, 0.05, 0.06, 0.02, 0.05)

geo_village <- geo_island %>%
  filter(geo %in% urban) %>%
  select(year, numerator, denominator) %>%
  expand_grid(geo = villages) %>%
  mutate(wt = village_wt[match(geo, villages)]) %>%
  group_by(year) %>%
  mutate(numerator = as.numeric(rmultinom(1, first(numerator), wt)[, 1]),
         denominator = round(denominator * wt), geo_level = "village") %>%
  ungroup()

geo_oi_st <- geo_island %>%
  mutate(geo = if_else(geo %in% urban, "st", "oi"), geo_level = "oi_st") %>%
  group_by(year, geo_level, geo) %>%
  summarise(numerator = sum(numerator), denominator = sum(denominator), .groups = "drop")

# by_geography_year --------------------------------------------------

by_geo <- bind_rows(select(geo_island, year, geo_level, geo, numerator, denominator),
                    select(geo_village, year, geo_level, geo, numerator, denominator), geo_oi_st) %>%
  mutate(sex = "total", age_group = "all")

by_geography_year <- bind_rows(
  by_geo %>% mutate(measure = "notifications", denominator = NA_real_, value = numerator),
  by_geo %>% mutate(measure = "cnr_per_100k", value = round(numerator / denominator * 1e5, 1))
) %>%
  mutate(notes = dummy_note) %>%
  select(year, geo_level, geo, sex, age_group, measure, numerator, denominator, value, notes) %>%
  arrange(geo_level, geo, year, measure)

# by_age_sex_year (national) and plot_trend_child (ages 0-9, national/ST/OI) ----

age_groups <- c("0-4", "5-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65+")
age_wt     <- c(0.09, 0.15, 0.20, 0.17, 0.13, 0.11, 0.09, 0.06)

age_oi_st <- geo_oi_st %>%
  expand_grid(age_group = age_groups) %>%
  mutate(wt = age_wt[match(age_group, age_groups)]) %>%
  group_by(year, geo) %>%
  mutate(numerator = as.numeric(rmultinom(1, first(numerator), wt)[, 1])) %>%
  ungroup()

by_age_sex_year <- age_oi_st %>%
  group_by(year, age_group) %>%
  summarise(numerator = sum(numerator), .groups = "drop") %>%
  mutate(geo_level = "national", geo = "kiribati", sex = "total",
         child_0_14 = age_group %in% c("0-4", "5-14"),
         measure = "notifications", value = numerator, numerator = NA_real_,
         denominator = NA_real_, notes = dummy_note) %>%
  select(year, geo_level, geo, sex, age_group, child_0_14, measure, numerator, denominator, value, notes)

# plot_trend_* tables: year, n, total, prop (0-1), geo, geo_label
geo_labels <- c(national = "National", oi = "Outer Islands", st = "South Tarawa")

add_national <- function(d) {
  bind_rows(d, d %>% group_by(year) %>% summarise(n = sum(n), total = sum(total)) %>% mutate(geo = "national")) %>%
    mutate(prop = n / total, geo_label = geo_labels[geo]) %>%
    select(year, n, total, prop, geo, geo_label) %>%
    arrange(geo, year)
}

# 0-9 taken as all of 0-4 plus about half of 5-14
plot_trend_child <- age_oi_st %>%
  group_by(year, geo) %>%
  summarise(n = sum(numerator[age_group == "0-4"]) + round(sum(numerator[age_group == "5-14"]) / 2),
            total = sum(numerator), .groups = "drop") %>%
  add_national()

plot_trend_bc <- geo_oi_st %>%
  mutate(p_bc = plogis(-0.6 + 0.05 * (year - 1998) + if_else(geo == "oi", 0.3, 0) +
                         rnorm(n(), 0, 0.2))) %>%
  transmute(year, geo, n = rbinom(n(), numerator, p_bc), total = numerator) %>%
  add_national()

# by_bact_site_year, case_type_year (national) and plot_trend_monthly --------------

national <- geo_oi_st %>% group_by(year) %>% summarise(n = sum(numerator), .groups = "drop")

long_national <- function(d, ...) {
  d %>%
    mutate(geo_level = "national", geo = "kiribati", sex = "total", age_group = "all",
           measure = "notifications", numerator = NA_real_, denominator = NA_real_, notes = dummy_note, ...)
}

by_bact_site_year <- national %>%
  expand_grid(tibble(bact_status = c("bc", "cd", "bc", "cd"), site = c("ptb", "ptb", "eptb", "eptb"),
                     wt = c(0.45, 0.25, 0.05, 0.25))) %>%
  group_by(year) %>%
  mutate(value = as.numeric(rmultinom(1, first(n), wt)[, 1])) %>%
  ungroup() %>%
  long_national() %>%
  select(year, geo_level, geo, sex, age_group, bact_status, site, measure, numerator, denominator, value, notes)

case_type_year <- national %>%
  expand_grid(tibble(case_type = c("new", "relapse", "ltfu", "other"), wt = c(0.92, 0.04, 0.02, 0.02))) %>%
  group_by(year) %>%
  mutate(value = as.numeric(rmultinom(1, first(n), wt)[, 1])) %>%
  ungroup() %>%
  long_national() %>%
  select(year, geo_level, geo, sex, age_group, case_type, measure, numerator, denominator, value, notes)

plot_trend_monthly <- national %>%
  expand_grid(month = 1:12) %>%
  group_by(year) %>%
  mutate(n = as.numeric(rmultinom(1, first(n), rep(1, 12))[, 1])) %>%
  ungroup() %>%
  transmute(month_date = as.Date(sprintf("%d-%02d-01", year, month)), n)

# Write --------------------------------------------------------------------

write_csv(by_geography_year, file.path(out_dir, "by_geography_year.csv"), na = "")
write_csv(by_age_sex_year, file.path(out_dir, "by_age_sex_year.csv"), na = "")
write_csv(plot_trend_child, file.path(out_dir, "plot_trend_child.csv"), na = "")
write_csv(plot_trend_bc, file.path(out_dir, "plot_trend_bc.csv"), na = "")
write_csv(by_bact_site_year, file.path(out_dir, "by_bact_site_year.csv"), na = "")
write_csv(case_type_year, file.path(out_dir, "case_type_year.csv"), na = "")
write_csv(plot_trend_monthly, file.path(out_dir, "plot_trend_monthly.csv"), na = "")
message("Dummy register tables written to data-raw/dummy-register/")
