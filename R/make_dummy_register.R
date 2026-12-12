# make_dummy_register.R
# Builds DUMMY versions of the KI-TB-epirev aggregate tables in
# data/dummy/register/, with the same long format:
#   year, geo_level, geo, sex, age_group, [stratum columns], measure,
#   numerator, denominator, value, notes
# All values are random and made up. They exist only so the code runs without
# the real (local-only) tables. Re-run after changing the structure.
#
# The category labels (geo_level, geo, sex, age_group, measure, strata) are a
# best guess from the tables' README. Run R/check_register_schema.R locally on
# the real tables and align any labels that differ.

source(here::here("R", "00_setup.R"))
set.seed(20261212)

years   <- 1998:2024
out     <- file.path(path_dummy, "register")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dummy_note <- "DUMMY: made-up values"

# Islands from the census file (so names match the census loader); South Tarawa
# and Betio are the urban islands.
islands <- census_island_profile() |>
  filter(indicator == "population", year == 2020) |>
  select(geo = island, pop2020 = value)
urban <- c("South Tarawa", "Betio")

pop_growth <- function(pop2020, yr) round(pop2020 * 1.018^(yr - 2020))

# ---- by_geography_year -------------------------------------------------------
geo_island <- tidyr::expand_grid(islands, year = years) |>
  mutate(
    geo_level = "island",
    denominator = pop_growth(pop2020, year),
    base_cnr = if_else(geo %in% urban, 450, 250) * exp(rnorm(n(), 0, 0.15)),
    acf = if_else(year %in% acf_period[["start"]]:acf_period[["end"]], 1.4, 1),
    numerator = rpois(n(), denominator * base_cnr * acf / 1e5)
  )

geo_oi_st <- geo_island |>
  mutate(geo = if_else(geo %in% urban, "South Tarawa", "Outer Islands"),
         geo_level = "oi_st") |>
  group_by(year, geo_level, geo) |>
  summarise(numerator = sum(numerator), denominator = sum(denominator), .groups = "drop")

by_geo <- bind_rows(select(geo_island, year, geo_level, geo, numerator, denominator),
                    geo_oi_st) |>
  mutate(sex = "total", age_group = "all")

by_geography_year <- bind_rows(
  by_geo |> mutate(measure = "notifications", denominator = NA_real_, value = numerator),
  by_geo |> mutate(measure = "cnr_per_100k", value = round(numerator / denominator * 1e5, 1))
) |>
  mutate(notes = dummy_note) |>
  select(year, geo_level, geo, sex, age_group, measure, numerator, denominator, value, notes) |>
  arrange(geo_level, geo, year, measure)

# ---- notifications_by_year -------------------------------------------------------
nat <- geo_oi_st |>
  group_by(year) |>
  summarise(numerator = sum(numerator), denominator = sum(denominator))
notifications_by_year <- bind_rows(
  nat |> mutate(measure = "notifications", denominator = NA_real_, value = numerator),
  nat |> mutate(measure = "cnr_per_100k", value = round(numerator / denominator * 1e5, 1))
) |>
  mutate(geo_level = "national", geo = "Kiribati", sex = "total", age_group = "all",
         notes = dummy_note) |>
  select(year, geo_level, geo, sex, age_group, measure, numerator, denominator, value, notes)

# ---- by_age_sex_year (national and, for F-d, by ST/OI) ---------------------------
age_groups <- c("0-4", "5-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65+")
age_wt     <- c(0.09, 0.15, 0.20, 0.17, 0.13, 0.11, 0.09, 0.06)
by_age <- geo_oi_st |>
  tidyr::expand_grid(age_group = age_groups) |>
  mutate(wt = age_wt[match(age_group, age_groups)] *
           if_else(age_group %in% c("0-4", "5-14") & geo == "South Tarawa", 1.1, 1)) |>
  group_by(year, geo) |>
  mutate(numerator = as.numeric(rmultinom(1, first(numerator), wt)[, 1])) |>
  ungroup() |>
  mutate(geo_level = "oi_st", sex = "total",
         child_0_14 = age_group %in% c("0-4", "5-14"),
         measure = "notifications", denominator = NA_real_, value = numerator,
         notes = dummy_note) |>
  select(year, geo_level, geo, sex, age_group, child_0_14, measure, numerator, denominator, value, notes)

# ---- by_bact_site_year (by ST/OI) ----------------------------------------------
by_bact <- geo_oi_st |>
  mutate(p_bc = plogis(-0.6 + 0.05 * (year - 1998) + if_else(geo == "Outer Islands", 0.3, 0) +
                         rnorm(n(), 0, 0.2)),
         bc = rbinom(n(), numerator, p_bc)) |>
  transmute(year, geo, all = numerator, bc, cd = numerator - bc) |>
  pivot_longer(c(bc, cd), names_to = "bact_status", values_to = "numerator") |>
  mutate(geo_level = "oi_st", sex = "total", age_group = "all", site = "all",
         measure = "pct_of_notifications", denominator = all,
         value = round(numerator / denominator * 100, 1), notes = dummy_note) |>
  select(year, geo_level, geo, sex, age_group, bact_status, site, measure, numerator, denominator, value, notes)

# ---- Write -----------------------------------------------------------------------
write_csv(notifications_by_year, file.path(out, "notifications_by_year.csv"), na = "")
write_csv(by_geography_year,     file.path(out, "by_geography_year.csv"),     na = "")
write_csv(by_age,                file.path(out, "by_age_sex_year.csv"),       na = "")
write_csv(by_bact,               file.path(out, "by_bact_site_year.csv"),     na = "")
writeLines(c(
  "# DUMMY register tables",
  "",
  "Made-up values with the same long format as the KI-TB-epirev aggregate tables.",
  "Generated by `R/make_dummy_register.R` (seed 20261212). For testing code only.",
  "Never use these numbers in any output. The real tables stay local (see README)."
), file.path(out, "README.md"))
message("Dummy register tables written to ", out)
