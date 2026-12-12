# 04_register.R
# Aggregate TB register tables from KI-TB-epirev (route c: LOCAL ONLY).
#
# These tables are non-public NTP data (project rule D-006). They are never
# copied into this repository. The code reads them from a folder set in the
# environment variable KI_TB_REGISTER_TABLES, e.g. in a project-level
# .Renviron file (gitignored):
#
#   KI_TB_REGISTER_TABLES=C:/Users/jerem/gitR/KI-TB-epirev/outputs/261212_tb_register_mc_21_2025_rec_250403/tables
#
# If the variable is unset, or the folder does not exist, the code uses the
# DUMMY tables in data/dummy/register/ instead. They have the same structure
# and made-up values, so the pipeline runs anywhere (including in the cloud).
#
# Figures that use register data are written to outputs/local/ (real data) or
# outputs/dummy/ (dummy data). Both are gitignored.

register_dir <- function() {
  p <- Sys.getenv("KI_TB_REGISTER_TABLES", unset = "")
  if (nzchar(p) && dir.exists(p)) return(normalizePath(p, winslash = "/"))
  file.path(path_dummy, "register")
}

register_mode <- function() {
  if (identical(register_dir(), file.path(path_dummy, "register"))) "dummy" else "local"
}

#' Output folder for a figure: public data only -> outputs/public (committed);
#' anything using register data -> outputs/local or outputs/dummy (gitignored).
out_dir <- function(uses_register) {
  if (!uses_register) return(path_out_pub)
  if (register_mode() == "local") path_out_loc else path_out_dum
}

#' Caption note to add on any figure built from register tables.
register_caption <- function() {
  if (register_mode() == "dummy") {
    "DUMMY REGISTER DATA: made-up values for testing only. Do not use."
  } else {
    "NTP TB register (aggregate tables, KI-TB-epirev)."
  }
}

#' Read one aggregate register table by base name (e.g. "by_geography_year").
register_read <- function(name) {
  f <- file.path(register_dir(), paste0(name, ".csv"))
  if (!file.exists(f)) stop("Register table not found: ", f, call. = FALSE)
  read_csv(f, show_col_types = FALSE, guess_max = 1e5)
}

if (register_mode() == "dummy") {
  message("Register tables: using DUMMY data (set KI_TB_REGISTER_TABLES to use real tables).")
} else {
  message("Register tables: reading LOCAL tables from ", register_dir())
}
