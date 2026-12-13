# Title and Description --------------------------------------------
# Shared constants, helpers and data loaders for KI-TB-NSP-SA-data
# Purpose: Read each source into a tidy tibble. Used by 01_load_data.R
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-13
#
# Design:
# - Functions and constants only; no file writing
# - Safe to source from scripts or Quarto
# - Tidyverse-first, magrittr pipe

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(readxl)

# Constants ---------------------------------------------------------

# WHO Global TB Report release used for headline figures (decision D-012)
who_report_year   <- 2026
who_snapshot_date <- "2026-08-25"
who_repo_raw      <- "https://raw.githubusercontent.com/GTB-TME/gtbreport2026/main/gtb_database"

# WHO files used, relative to gtb_database/
who_files <- c(
  estimates     = "estimates/TB_burden_estimates_countries_2026-08-25.csv",
  estimates_age = "estimates/TB_burden_estimates_age_sex_2026-08-25.csv",
  notifications = "reported_data/TB_notifications_2026-08-25.csv"
)

# PEARL active case finding: Nanikai pilot Q4 2022, then continuous from
# April 2023 (ongoing December 2026)
acf_pilot_year <- 2022
acf_start_year <- 2023

# Download cache for online sources (gitignored)
cache_dir <- here("data-processed", "cache")


# Download helper ---------------------------------------------------

# Download a file once into cache_dir and return its local path
get_cached_file <- function(url, subdir, refresh = FALSE) {
  dest <- file.path(cache_dir, subdir, basename(url))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (refresh || !file.exists(dest)) {
    message("Downloading ", url)
    options(timeout = max(300, getOption("timeout")))
    download.file(url, dest, mode = "wb", quiet = TRUE)
  }
  dest
}


# WHO Global TB database ------------------------------------------------

# Read one WHO GTB CSV (downloaded from GitHub), Kiribati rows only
read_who <- function(dataset, iso3_code = "KIR") {
  path <- get_cached_file(paste(who_repo_raw, who_files[[dataset]], sep = "/"),
                          paste0("who-gtb-", who_report_year))
  read_csv(path, show_col_types = FALSE, guess_max = 1e5) %>%
    filter(iso3 == iso3_code)
}

# Standard columns for WHO incidence estimates (both rounds)
tidy_who_estimates <- function(d, source_label) {
  d %>%
    transmute(
      year, source = source_label, pop = e_pop_num,
      inc_100k = e_inc_100k, inc_100k_lo = e_inc_100k_lo, inc_100k_hi = e_inc_100k_hi,
      inc_num = e_inc_num, inc_num_lo = e_inc_num_lo, inc_num_hi = e_inc_num_hi,
      mort_num = e_mort_num, mort_num_lo = e_mort_num_lo, mort_num_hi = e_mort_num_hi
    )
}

# WHO estimates, current round (downloaded)
load_who_estimates <- function() {
  read_who("estimates") %>%
    tidy_who_estimates(paste("WHO", who_report_year, "report"))
}

# WHO estimates, 2025 round (committed copy; no longer on GitHub as CSV)
load_who_estimates_2025 <- function() {
  read_csv(here("data-raw", "who-gtb-2025round", "estimates_2025round_extranet_2026-12-11.csv"),
           show_col_types = FALSE, guess_max = 1e5) %>%
    filter(iso3 == "KIR") %>%
    tidy_who_estimates("WHO 2025 report")
}

# Notified new and relapse cases, as reported to WHO
load_who_notified <- function() {
  read_who("notifications") %>%
    select(year, c_newinc, new_labconf, new_clindx, new_ep, ret_rel_labconf, ret_rel_clindx, ret_rel_ep,
           pulm_labconf_new, pulm_labconf_rec, ep_newinc, matches("^newrel_[mf](04|514|014|1524|2534|3544|4554|5564|65)$"))
}

# WHO estimated incidence by age, sex and risk factor (latest year only)
# risk_factor: all, alc, smk, dia, und
load_who_incidence_age <- function() {
  read_who("estimates_age") %>%
    filter(measure == "inc", unit == "num") %>%
    select(year, age_group, sex, risk_factor, best, lo, hi)
}


# Same, 2025 report round (year 2024; committed, see data-raw/who-gtb-2025round/PROVENANCE.md)
load_who_incidence_age_2025 <- function() {
  read_csv(here("data-raw", "who-gtb-2025round", "estimates_age_sex_2025round_KIR_extranet_2026-12-13.csv"),
           show_col_types = FALSE) %>%
    filter(measure == "inc", unit == "num") %>%
    select(year, age_group, sex, risk_factor, best, lo, hi)
}

# WHO estimated incidence by age, 2025 report round, every year 2000-2024: the
# age-sex disaggregation output in the report's code repository (the database
# files hold the latest year only). Kiribati, both sexes
load_who_incidence_age_series_2025 <- function() {
  path <- get_cached_file("https://raw.githubusercontent.com/GTB-TME/gtbreport2025/main/disaggregation/output/db_estimates_country_all.Rdata",
                          "who-gtbreport2025")
  e <- new.env()
  load(path, envir = e)
  as_tibble(e$db_estimates_country_all) %>%
    filter(iso3 == "KIR", measure == "inc", unit == "num", sex == "a") %>%
    select(year, age_group, best, lo, hi)
}

# FAO prevalence of undernourishment (% of population), via the World Bank API.
# This is the undernutrition exposure WHO uses for its attributable cases
load_undernourishment <- function() {
  url <- "https://api.worldbank.org/v2/country/KIR/indicator/SN.ITK.DEFC.ZS?format=json&per_page=100"
  dest <- file.path(cache_dir, "world-bank", "SN.ITK.DEFC.ZS_KIR.json")
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(dest)) {
    message("Downloading ", url)
    download.file(url, dest, mode = "wb", quiet = TRUE)
  }
  jsonlite::fromJSON(dest)[[2]] %>%
    as_tibble() %>%
    transmute(year = as.integer(date), value) %>%
    filter(!is.na(value))
}


# WHO Global TB database: exploratory gallery ------------------------------

# Every WHO reported-data file used by the WHO data figures (build_x_*() in R/03_output_functions.R).
# Laboratory and policy data are not in the GitHub release, so they come from
# the WHO TB data download service (latest data the service holds)
who_explore_files <- c(
  notifications  = "reported_data/TB_notifications_2026-08-25.csv",
  outcomes       = "reported_data/TB_outcomes_2026-08-25.csv",
  outcomes_age   = "reported_data/TB_outcomes_age_sex_2026-08-25.csv",
  contact_tpt    = "reported_data/TB_contact_tpt_2026-08-25.csv",
  dr_surveillance = "reported_data/TB_dr_surveillance_2026-08-25.csv",
  community      = "reported_data/TB_community_engagement_2026-08-25.csv",
  budget         = "reported_data/TB_budget_2026-08-25.csv",
  expenditure    = "reported_data/TB_expenditure_utilisation_2026-08-25.csv",
  estimates      = "estimates/TB_burden_estimates_countries_2026-08-25.csv",
  estimates_age  = "estimates/TB_burden_estimates_age_sex_2026-08-25.csv"
)
who_download_service <- "https://extranet.who.int/tme/generateCSV.asp?ds="
who_service_files    <- c(labs = "labs")

# Pacific peers with enough notifications for ratios (Kiribati first)
pacific_peers <- c(KIR = "Kiribati", FJI = "Fiji", FSM = "Micronesia (Fed. States)",
                   MHL = "Marshall Islands", PNG = "Papua New Guinea",
                   SLB = "Solomon Islands", VUT = "Vanuatu")

# Load every gallery file as a named list, rows for the Pacific peers only
load_who_explore <- function() {
  gh <- map(who_explore_files, ~ get_cached_file(paste(who_repo_raw, .x, sep = "/"),
                                                  paste0("who-gtb-", who_report_year)))
  svc <- map(who_service_files, function(ds) {
    dest <- file.path(cache_dir, "who-download-service", paste0(ds, ".csv"))
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    if (!file.exists(dest)) download.file(paste0(who_download_service, ds), dest, mode = "wb", quiet = TRUE)
    dest
  })
  c(gh, svc) %>%
    map(~ read_csv(.x, show_col_types = FALSE, guess_max = 1e5) %>%
          filter(iso3 %in% names(pacific_peers)))
}


# IHME GBD 2023 -----------------------------------------------------------

# Read a GBD extract straight from its committed zip, tidy column names
read_gbd_zip <- function(zip_name) {
  zip_path <- here("data-raw", "ihme-gbd", zip_name)
  csv_name <- unzip(zip_path, list = TRUE)$Name %>% str_subset("^IHME-GBD.*\\.csv$")
  read_csv(unz(zip_path, csv_name), show_col_types = FALSE, guess_max = 1e5) %>%
    select(-ends_with("_id"), -any_of("population_group_name")) %>%
    rename_with(~ str_remove(.x, "_name$"))
}

# GBD TB incidence, all ages, both sexes (rate and number)
load_gbd_incidence <- function() {
  read_gbd_zip("gbd-tb-kiribati.zip") %>%
    filter(measure == "Incidence", cause == "Tuberculosis", sex == "Both", age == "All ages") %>%
    select(year, metric, val, lower, upper) %>%
    pivot_wider(names_from = metric, values_from = c(val, lower, upper)) %>%
    transmute(
      year, source = "GBD 2023",
      inc_100k = val_Rate, inc_100k_lo = lower_Rate, inc_100k_hi = upper_Rate,
      inc_num = val_Number, inc_num_lo = lower_Number, inc_num_hi = upper_Number
    )
}

# GBD TB incidence (number) by GBD age group, both sexes, from 2000
load_gbd_incidence_age <- function() {
  read_gbd_zip("gbd-tb-kiribati.zip") %>%
    filter(measure == "Incidence", cause == "Tuberculosis", sex == "Both", metric == "Number",
           !age %in% c("All ages", "Age-standardized"), year >= 2000) %>%
    select(year, age, val, lower, upper)
}

# GBD % of TB deaths attributable to individual risks by age group, both sexes
load_gbd_risks_age <- function() {
  read_gbd_zip("gbd-tb-risks-individual-kiribati.zip") %>%
    filter(sex == "Both", metric == "Percent", measure == "Deaths",
           !age %in% c("All ages", "Age-standardized"), rei != "All risk factors") %>%
    select(year, age, rei, val, lower, upper)
}

# GBD % of TB deaths attributable to individual risks, both sexes, all ages
load_gbd_risks <- function() {
  read_gbd_zip("gbd-tb-risks-individual-kiribati.zip") %>%
    filter(sex == "Both", age == "All ages", metric == "Percent", measure == "Deaths") %>%
    select(year, rei, val, lower, upper)
}


# Census 2020 island profile ------------------------------------------------

# Island indicators, 2015 and 2020, long format. One sheet per island; the
# island's own block has labels in column A, 2015 in column D, 2020 in column E
load_census_islands <- function() {
  path <- here("data-raw", "nso-census", "census2020_island_profile_D301.xlsx")
  labels <- read_csv(here("data-raw", "lookup", "census_labels.csv"), show_col_types = FALSE)

  excel_sheets(path) %>%
    setdiff("Check") %>%
    map_dfr(~ read_excel(path, sheet = .x, col_names = FALSE, range = cell_cols("A:E"),
                         .name_repair = ~ paste0("c", seq_along(.x))) %>%
              mutate(sheet = str_squish(.x))) %>%
    mutate(label = str_squish(c1)) %>%
    inner_join(labels, by = "label") %>%
    distinct(sheet, indicator, .keep_all = TRUE) %>%
    transmute(sheet, indicator,
              `2015` = suppressWarnings(as.numeric(c4)),
              `2020` = suppressWarnings(as.numeric(c5))) %>%
    pivot_longer(c(`2015`, `2020`), names_to = "year", values_to = "value",
                 names_transform = as.integer) %>%
    left_join(read_csv(here("data-raw", "lookup", "island_names.csv"), show_col_types = FALSE),
              by = c("sheet" = "name_variant")) %>%
    select(island, indicator, year, value)
}


# Transcribed survey tables -------------------------------------------------------

load_steps <- function() {
  read_csv(here("data-raw", "steps", "steps_2015_16_factsheet_D114.csv"), show_col_types = FALSE)
}

load_hies_strata <- function() {
  read_csv(here("data-raw", "hies", "hies_2019_20_table63_expenditure_by_stratum_D349.csv"),
           show_col_types = FALSE)
}


# Register tables (local only) ------------------------------------------------------
#
# Non-public NTP data (rule D-006): never copied into this repository. Set
# KI_TB_REGISTER_TABLES in a project .Renviron (gitignored) to the KI-TB-epirev
# outputs/<run>/tables folder. If unset, the dummy tables in
# data-raw/dummy-register/ are used (made-up values, same structure).

get_register_dir <- function() {
  p <- Sys.getenv("KI_TB_REGISTER_TABLES")
  if (nzchar(p) && dir.exists(p)) p else here("data-raw", "dummy-register")
}

# Reference for output folder names: the epirev run name, or "dummy"
get_register_ref <- function() {
  if (get_register_dir() == here("data-raw", "dummy-register")) "dummy-register"
  else basename(dirname(get_register_dir()))
}

read_register <- function(table_name) {
  read_csv(file.path(get_register_dir(), paste0(table_name, ".csv")),
           show_col_types = FALSE, guess_max = 1e5)
}


# Lookups --------------------------------------------------------------------------------

# Island name variants (census sheets, register labels) -> standard island name,
# with HIES stratum (division) and South Tarawa / outer islands
load_island_lookup <- function() {
  read_csv(here("data-raw", "lookup", "island_names.csv"), show_col_types = FALSE) %>%
    left_join(read_csv(here("data-raw", "lookup", "island_division.csv"), show_col_types = FALSE),
              by = "island")
}
