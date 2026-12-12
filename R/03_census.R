# 03_census.R
# Kiribati 2020 Population and Housing Census, island profile table (D301).
# Route (b): committed as downloaded in data/raw/nso-census/.
# One sheet per island; the first block of each sheet has the island's own
# figures, with 2015 in column D and 2020 in column E.

census_file <- function() {
  file.path(path_raw, "nso-census", "census2020_island_profile_D301.xlsx")
}

#' Island-level census indicators, 2015 and 2020 (long format).
#' Indicators: population, land_km2, density_per_km2, households,
#' persons_in_households, avg_household_size (rounded, as published) and
#' persons_per_household (derived, unrounded).
census_island_profile <- function() {
  f <- census_file()
  sheets <- setdiff(readxl::excel_sheets(f), "Check")
  wanted <- c(
    "Population (Census)"                      = "population",
    "Land area, km2"                           = "land_km2",
    "Population density, people per km2"       = "density_per_km2",
    "Number of private households"             = "households",
    "Number of persons in private households"  = "persons_in_households",
    "Average household size"                   = "avg_household_size"
  )
  purrr::map_dfr(sheets, function(s) {
    d <- suppressMessages(readxl::read_excel(f, sheet = s, col_names = FALSE,
                                             range = readxl::cell_cols("A:E")))
    names(d) <- paste0("c", seq_along(d))
    d |>
      mutate(label = str_squish(c1)) |>
      filter(label %in% names(wanted)) |>
      distinct(label, .keep_all = TRUE) |>
      transmute(
        island = str_squish(s),
        indicator = unname(wanted[label]),
        `2015` = suppressWarnings(as.numeric(c4)),
        `2020` = suppressWarnings(as.numeric(c5))
      )
  }) |>
    pivot_longer(c(`2015`, `2020`), names_to = "year", values_to = "value",
                 names_transform = as.integer) |>
    mutate(island = recode(island,
                           NTabiteuea = "North Tabiteuea",
                           STabiteuea = "South Tabiteuea")) |>
    census_add_hh_size()
}

# The sheet's average household size is rounded to a whole number, so derive
# it from persons in private households / private households instead.
census_add_hh_size <- function(d) {
  calc <- d |>
    filter(indicator %in% c("households", "persons_in_households")) |>
    pivot_wider(names_from = indicator, values_from = value) |>
    transmute(island, year, indicator = "persons_per_household",
              value = persons_in_households / households)
  bind_rows(d, calc) |> arrange(island, indicator, year)
}
