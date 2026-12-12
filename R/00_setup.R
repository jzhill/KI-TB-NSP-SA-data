# 00_setup.R
# Packages, paths, shared constants and plot theme. Sourced by run_all.R and
# by every figure script, so each script can also be run on its own.

# ---- Packages ---------------------------------------------------------------
pkgs <- c(
  "dplyr", "tidyr", "readr", "stringr", "purrr", "tibble", "forcats",
  "ggplot2", "scales", "readxl", "here", "knitr", "patchwork"
)
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(
    "Missing packages: ", paste(missing_pkgs, collapse = ", "),
    "\nInstall with renv::install(c(\"", paste(missing_pkgs, collapse = "\", \""), "\"))",
    " or install.packages().",
    call. = FALSE
  )
}
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(purrr)
  library(ggplot2)
})

# ---- Paths ------------------------------------------------------------------
root <- here::here()
path_raw      <- file.path(root, "data", "raw")
path_cache    <- file.path(root, "data", "cache")       # gitignored
path_dummy    <- file.path(root, "data", "dummy")
path_land     <- file.path(root, "data", "landscape")
path_out_pub  <- file.path(root, "outputs", "public")   # committed: public data only
path_out_loc  <- file.path(root, "outputs", "local")    # gitignored: uses register data
path_out_dum  <- file.path(root, "outputs", "dummy")    # gitignored: uses dummy register data

for (p in c(path_cache, path_out_pub, path_out_loc, path_out_dum)) {
  dir.create(file.path(p), recursive = TRUE, showWarnings = FALSE)
}

# ---- Shared constants -------------------------------------------------------
# WHO Global TB Report release used for headline figures (decision D-012).
who_report_year   <- 2026
who_snapshot_date <- "2026-08-25"
who_repo_raw      <- sprintf(
  "https://raw.githubusercontent.com/GTB-TME/gtbreport%d/main/gtb_database",
  who_report_year
)

# Active case finding period to mark on time-series figures (PEARL ACF).
# Check and adjust: Jeremy, set the exact years here.
acf_period <- c(start = 2023, end = 2024)
acf_label  <- "PEARL active case finding"

# ---- Plot theme ---------------------------------------------------------------
# Okabe-Ito based palette: colour-blind safe, prints in greyscale.
pal <- c(
  notified   = "#000000",
  who_2026   = "#0072B2",
  who_2025   = "#56B4E9",
  gbd        = "#D55E00",
  st         = "#009E73",
  oi         = "#E69F00",
  grey       = "#999999"
)

theme_sa <- function(base_size = 10) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.line = element_line(colour = "grey40", linewidth = 0.3),
      axis.ticks = element_line(colour = "grey40", linewidth = 0.3),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.caption = element_text(hjust = 0, colour = "grey30", size = rel(0.8)),
      plot.title = element_text(face = "bold")
    )
}

# Save a figure as PNG (for the draft) and PDF (vector, for print),
# plus the plotted data as CSV beside it.
save_figure <- function(plot, data, name, dir, width = 17, height = 10) {
  fig_dir <- file.path(dir, "figures")
  dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot,
         width = width, height = height, units = "cm", dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), plot,
         width = width, height = height, units = "cm")
  write_csv(data, file.path(fig_dir, paste0(name, ".csv")), na = "")
  message("Saved ", file.path(fig_dir, name), " (.png, .pdf, .csv)")
  invisible(file.path(fig_dir, name))
}

# Load the data access functions
for (f in c("01_who_gtb.R", "02_gbd.R", "03_census.R", "04_register.R")) {
  source(file.path(root, "R", f))
}
