# Agent instructions: KI-TB-NSP-SA-data

Instructions for AI agents (and a style guide for human contributors) working in this repository. They follow the conventions of the owner's other projects (KI-TB-epirev, PEARL). Read `README.md` first for what the project is.

## Role and collaboration

- The user is a medical doctor and public health and TB epidemiology expert with a self-taught R background. Do not explain TB epidemiology; do explain non-obvious code choices briefly.
- Be direct and concise. Use numbered lists when raising several points, so the user can reply by number.
- State assumptions; if unsure, ask before writing a full solution. Push back when a simpler approach exists.
- **Surgical changes:** touch only what the request needs. Don't refactor, rename objects or "improve" adjacent code without permission; suggest it briefly instead. If you notice dead code, mention it, don't delete it.
- **New functions:** don't add new functions unless asked or clearly needed for the request; suggest them concisely.
- **Simple implementation:** no configurability that wasn't asked for; no error handling for impossible cases.
- Flag every change, however small, when proposing a patch, with a QA check (for example "run `count(island)` after the join to check for NA").
- Update this file if you add a new architectural pattern.

## Data governance (critical)

- **The repository is public.** Never commit local machine paths, device or user names, private folder names or personal details. Use placeholders such as `<path to your local KI-TB-epirev outputs>`.
- **No register or patient-level data, ever** (project rule D-006). NTP register tables, even aggregate ones, are non-public: they are read from a local path set in `.Renviron` (gitignored) and never copied into the repo, uploaded to AI tools, or printed in chat. Agents work with the dummy tables in `data-raw/dummy-register/`.
- To learn the structure of the real tables, ask the user to run `R/04_check_register_schema.R` (it prints column names and labels only) rather than asking for rows or counts.
- `data-raw/` holds public files only, each with a `PROVENANCE.md`. Generated outputs (`outputs/`, `figures/`, `reports/`, `data-processed/`) are gitignored, so register-based figures can never be committed by accident.

## Pipeline

Numbered scripts run in order; `04_` scripts are auxiliary helpers, not pipeline steps.

| Script | Does |
|---|---|
| `R/functions_all.R` | Constants (WHO release, PEARL ACF dates), download helper, one loader per source (`load_*()`), register path logic |
| `R/01_load_data.R` | Loads every source and saves the list `data-processed/sa_inputs.qs2` |
| `R/02_tidy_data.R` | Joins and derives the analysis tables behind each figure; saves `data-processed/sa_tidy.qs2` |
| `R/03_output_functions.R` | Library of plot/table functions (`plot_*()`, `build_*()`), theme `theme_sa()`, palette `pal_sa`. Functions only, no file I/O |
| `R/03_run_outputs.R` | Console runner: calls the functions and writes `outputs/figures/` (PNG + PDF), with the data behind each figure as CSV in `outputs/tables/`; overwrites the last run and records the data inputs in `outputs/README.md` |
| `R/03_explore_who_functions.R` | Exploratory gallery library: `build_x_*()` / `plot_x_*()` pairs for candidate figures X01-X16 from the full WHO Global TB database (Kiribati and Pacific peers). Uses `theme_sa()` and `pal_sa` |
| `R/03_run_explore_who.R` | Console runner for the gallery: downloads the WHO files (`load_who_explore()`), writes `outputs/explore-who/` (PNG + CSV per figure). Public WHO data only; independent of 01-03 |
| `R/03_run_package.R` | Renders `quarto/ki_tb_figure_package.qmd` (every figure, in three numbered sections, interactive via ggiraph) to one self-contained HTML in `outputs/package/`. Run after 01, 02 and `03_run_explore_who.R`. Holds register figures: team only, never committed |
| `R/04_make_dummy_register.R` | Rebuilds the dummy register tables |
| `R/04_check_register_schema.R` | Run locally: prints the real register tables' structure without numbers |

Exploratory WHO figures keep their data step in a `build_x_*()` function beside the plot function, since they read raw WHO tables directly; promote a figure into `02_`/`03_output_functions.R` if it goes into the SA. New outputs: add the data step to `02_`, a function to `03_output_functions.R`, and one call to `03_run_outputs.R`. Don't write one-off scripts. Superseded scripts go in `R/deprecated/` (reference only; never source or extend them).

## Data access routes

1. **Download in code** where a stable URL exists (WHO Global TB database on GitHub, `GTB-TME/gtbreport<year>`), cached in `data-processed/cache/`.
2. **Commit** small public files that can only be downloaded or transcribed by hand to `data-raw/<source>/` with a `PROVENANCE.md`.
3. **Local only** for anything non-public, via `.Renviron`, with dummy tables of the same structure in the repo.

## R and tidyverse standards

- **Pipe:** magrittr `%>%` only. Never the native pipe `|>`.
- **Tidyverse first:** `dplyr`, `tidyr`, `stringr`, `purrr`, `readr`, `ggplot2`. Base R only when much simpler.
- **Mapping categories:** prefer a lookup CSV in `data-raw/lookup/` plus a join over long `case_when()` or regex chains.
- **Paths:** always `here::here()`.
- **Headings:** RStudio outline format, `# Section Title ----` and `## Subsection ----` (at least 4 dashes). **No numbered headings** (renumbering is painful).
- **Script header:** `# Title and Description ----` block with purpose and last-modified date.
- **Intermediate objects:** `qs2::qs_save()` / `qs2::qs_read()` (`.qs2`).
- **Joins:** keep code idempotent; check row counts after joins.
- **Interactive figures:** use ggiraph `*_interactive` geoms with `tooltip = tip(...)` and `data_id` on the main marks of every plot function. They draw identically in PNG/PDF and give hover tooltips in the figure package. New figures get a section in `quarto/ki_tb_figure_package.qmd`.
- **Figures:** `theme_sa()` and `pal_sa` (colour-blind safe). Every figure names its sources and report rounds in the caption; register figures carry `caption_for_register()`.
- **WHO figures** always name the report round (decision D-012). WHO estimates are the headline source; GBD is shown alongside.
- **Language:** Australian English in labels, captions and documentation.

## Environment (renv)

- `.Rprofile` is base R only: it creates the standard folders and sources `renv/activate.R` (or runs `renv::init()` on first open). It works in RStudio and Positron.
- Package versions are pinned in `renv.lock`. Use `renv::install()` and `renv::snapshot()`, not `install.packages()`, and flag any lockfile change.
- Cloud agent sessions cannot reach CRAN; they test with conda-forge R packages and never write the lockfile.
