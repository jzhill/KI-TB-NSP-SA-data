# 01_who_gtb.R
# WHO Global TB database. Route (a): downloaded in code from the WHO GitHub
# release (GTB-TME/gtbreport<year>), cached in data/cache/ (gitignored).
# The previous round (2025 report) is no longer on GitHub as CSV, so the copy
# saved from the WHO extranet on 2026-12-11 is committed in data/raw/ (route b).

# Files in the release, relative to gtb_database/
who_files <- c(
  estimates      = "estimates/TB_burden_estimates_countries_%s.csv",
  estimates_age  = "estimates/TB_burden_estimates_age_sex_%s.csv",
  notifications  = "reported_data/TB_notifications_%s.csv",
  outcomes       = "reported_data/TB_outcomes_%s.csv",
  contact_tpt    = "reported_data/TB_contact_tpt_%s.csv",
  labs           = "reported_data/TB_laboratory_diagnostic_services_%s.csv",
  dictionary     = "dictionary/TB_dictionary_%s.csv"
)

#' Download (once) and read a WHO GTB CSV.
#' @param dataset name in who_files
#' @param iso3 country filter; NULL keeps all countries
#' @param refresh TRUE to re-download
who_read <- function(dataset, iso3 = "KIR", refresh = FALSE) {
  stopifnot(dataset %in% names(who_files))
  rel  <- sprintf(who_files[[dataset]], who_snapshot_date)
  url  <- paste(who_repo_raw, rel, sep = "/")
  dest <- file.path(path_cache, sprintf("who-gtb-%d", who_report_year), basename(rel))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (refresh || !file.exists(dest)) {
    message("Downloading ", url)
    old <- options(timeout = max(300, getOption("timeout"))); on.exit(options(old))
    utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  }
  d <- read_csv(dest, show_col_types = FALSE, guess_max = 1e5)
  if (!is.null(iso3) && "iso3" %in% names(d)) d <- filter(d, .data$iso3 %in% !!iso3)
  d
}

#' WHO incidence and mortality estimates, current round (long-ish, one row per year).
who_estimates <- function(iso3 = "KIR") {
  who_read("estimates", iso3) |>
    transmute(
      iso3, year,
      source = sprintf("WHO %d report", who_report_year),
      pop = e_pop_num,
      inc_100k = e_inc_100k, inc_100k_lo = e_inc_100k_lo, inc_100k_hi = e_inc_100k_hi,
      inc_num = e_inc_num, inc_num_lo = e_inc_num_lo, inc_num_hi = e_inc_num_hi,
      mort_num = e_mort_num, mort_num_lo = e_mort_num_lo, mort_num_hi = e_mort_num_hi,
      cdr = c_cdr, cdr_lo = c_cdr_lo, cdr_hi = c_cdr_hi
    )
}

#' WHO estimates from the previous round (2025 report, data to 2024),
#' from the committed extranet copy. Same columns as who_estimates().
who_estimates_2025round <- function(iso3 = "KIR") {
  f <- file.path(path_raw, "who-gtb-2025round", "estimates_2025round_extranet_2026-12-11.csv")
  read_csv(f, show_col_types = FALSE, guess_max = 1e5) |>
    filter(.data$iso3 %in% !!iso3) |>
    transmute(
      iso3, year,
      source = "WHO 2025 report",
      pop = e_pop_num,
      inc_100k = e_inc_100k, inc_100k_lo = e_inc_100k_lo, inc_100k_hi = e_inc_100k_hi,
      inc_num = e_inc_num, inc_num_lo = e_inc_num_lo, inc_num_hi = e_inc_num_hi,
      mort_num = e_mort_num, mort_num_lo = e_mort_num_lo, mort_num_hi = e_mort_num_hi,
      cdr = c_cdr, cdr_lo = c_cdr_lo, cdr_hi = c_cdr_hi
    )
}

#' Notified new and relapse cases (c_newinc) as reported to WHO.
who_notified <- function(iso3 = "KIR") {
  who_read("notifications", iso3) |>
    select(any_of(c("iso3", "year", "c_newinc", "new_labconf", "new_clindx",
                    "new_ep", "ret_rel_labconf", "ret_rel_clindx", "ret_rel_ep",
                    "c_new_014")))
}

#' WHO estimates of TB incidence attributable to five risk factors.
#' The 2026 round's attributable estimates are not yet public on GitHub
#' (inc_mort/analysis is withheld), so this reads the 2025 round (year 2024)
#' from GTB-TME/gtbreport2025, inc_mort/analysis/rf.rda (route a, cached).
#' Returns attributable incident cases (best, lo, hi) by risk factor.
who_attributable <- function(iso3 = "KIR", refresh = FALSE) {
  url  <- "https://raw.githubusercontent.com/GTB-TME/gtbreport2025/main/inc_mort/analysis/rf.rda"
  dest <- file.path(path_cache, "who-gtb-2025", "rf.rda")
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (refresh || !file.exists(dest)) {
    message("Downloading ", url)
    old <- options(timeout = max(300, getOption("timeout"))); on.exit(options(old))
    utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  }
  e <- new.env()
  load(dest, envir = e)
  as.data.frame(e$rf) |>
    filter(.data$iso3 %in% !!iso3, measure == "inc", unit == "num",
           !grepl("old$", risk.factor), sex == "a") |>
    transmute(iso3, year, risk_factor = risk.factor, age, best, lo, hi,
              source = "WHO 2025 report")
}
