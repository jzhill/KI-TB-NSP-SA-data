# annex_c_landscape.R
# SA Annex C: data landscape table. The source is the hand-maintained
# data/landscape/data_landscape.csv (one row per data source); this script
# renders it as a markdown table for the draft.

source(here::here("R", "00_setup.R"))

land <- read_csv(file.path(path_land, "data_landscape.csv"), show_col_types = FALSE)

annex <- land |>
  transmute(
    Source = source,
    Years = years,
    `Geographic level` = geographic_level,
    `Key variables` = key_variables,
    `Access status` = access_status,
    `What it answers for the NSP` = what_it_answers_for_the_nsp
  )

dir.create(file.path(path_out_pub, "tables"), recursive = TRUE, showWarnings = FALSE)
out <- file.path(path_out_pub, "tables", "annex_c_data_landscape.md")
writeLines(c(
  "# Annex C. Data landscape: sources available for TB planning in Kiribati",
  "",
  paste0("Generated from data/landscape/data_landscape.csv on ", Sys.Date(), "."),
  "",
  knitr::kable(annex, format = "pipe")
), out)
message("Saved ", out)
