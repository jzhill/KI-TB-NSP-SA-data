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

geo_oi_st <- geo_island %>%
  mutate(geo = if_else(geo %in% urban, "st", "oi"), geo_level = "oi_st") %>%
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

# Write --------------------------------------------------------------------

write_csv(by_geography_year, file.path(out_dir, "by_geography_year.csv"), na = "")
write_csv(by_age_sex_year, file.path(out_dir, "by_age_sex_year.csv"), na = "")
write_csv(plot_trend_child, file.path(out_dir, "plot_trend_child.csv"), na = "")
write_csv(plot_trend_bc, file.path(out_dir, "plot_trend_bc.csv"), na = "")
message("Dummy register tables written to data-raw/dummy-register/")
