# Title and Description --------------------------------------------
# 03_run_package.R
# Console runner for the interactive figure package
# Purpose: Render quarto/ki_tb_figure_package.qmd to one self-contained HTML
#          file in outputs/package/ (overwritten each run). Needs Quarto
#          (bundled with recent RStudio) and the outputs of 01_load_data.R,
#          02_tidy_data.R and 03_run_explore_who.R (data-processed/*.qs2)
# Drafted with Claude Code for the Kiribati TB NSP situation analysis
# Last modified: 2026-12-13

# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(qs2)

source(here("R", "functions_all.R"))
source(here("R", "03_output_functions.R"))

# Render ------------------------------------------------------------

out_dir <- here("outputs", "package")
unlink(out_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE)

qmd <- here("quarto", "ki_tb_figure_package.qmd")
status <- system2("quarto", c("render", shQuote(qmd), "--output-dir", shQuote(out_dir)))
stopifnot(status == 0)

# Quarto leaves no side files with embed-resources, but clear any _files folder
unlink(here("quarto", "ki_tb_figure_package_files"), recursive = TRUE)

writeLines(build_outputs_note(), here("outputs", "README.md"))
message(">>> Done: ", file.path(out_dir, "ki_tb_figure_package.html"))
