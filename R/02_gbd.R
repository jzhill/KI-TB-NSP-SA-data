# 02_gbd.R
# IHME GBD 2023 extracts (D353). Route (b): the zips exactly as downloaded by
# Jeremy from the GBD Results tool are committed in data/raw/ihme-gbd/ and read
# directly from the zip. See data/raw/ihme-gbd/PROVENANCE.md.

gbd_zips <- c(
  tb               = "gbd-tb-kiribati.zip",
  pacific          = "gbd-tb-pacific.zip",
  risks_all        = "gbd-tb-risks-kiribati.zip",
  risks_individual = "gbd-tb-risks-individual-kiribati.zip"
)

#' Read one GBD extract from its zip, with tidy column names.
#' Columns: measure, location, sex, age, cause, [rei], metric, year, val, lower, upper
gbd_read <- function(which = names(gbd_zips)) {
  which <- match.arg(which)
  zip <- file.path(path_raw, "ihme-gbd", gbd_zips[[which]])
  csv <- utils::unzip(zip, list = TRUE)$Name
  csv <- csv[grepl("^IHME-GBD.*\\.csv$", csv)]
  stopifnot(length(csv) == 1)
  d <- read_csv(unz(zip, csv), show_col_types = FALSE, guess_max = 1e5)
  d |>
    select(-ends_with("_id"), -any_of("population_group_name")) |>
    rename_with(~ str_remove(.x, "_name$"))
}

#' GBD all-ages TB incidence for Kiribati (rate per 100k and number), both sexes.
gbd_incidence <- function() {
  gbd_read("tb") |>
    filter(measure == "Incidence", cause == "Tuberculosis",
           sex == "Both", age == "All ages") |>
    select(year, metric, val, lower, upper) |>
    pivot_wider(names_from = metric, values_from = c(val, lower, upper)) |>
    transmute(
      year, source = "GBD 2023",
      inc_100k = val_Rate, inc_100k_lo = lower_Rate, inc_100k_hi = upper_Rate,
      inc_num = val_Number, inc_num_lo = lower_Number, inc_num_hi = upper_Number
    )
}
