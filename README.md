# KI-TB-NSP-SA-data

Integrated data analysis for the situation analysis (SA) of the Kiribati Tuberculosis National Strategic Plan 2027-2030. The code brings together WHO, GBD, census, survey and aggregate NTP register data to produce the integrated figures and tables in the SA draft, and is meant to grow into the data layer for a Kiribati TB data dashboard.

Contributors and AI agents: read [AGENTS.md](AGENTS.md) for coding standards and data rules.

## Quick start (RStudio or Positron)

1. Clone the repo and open the project (`KI-TB-NSP-SA-data.Rproj` in RStudio, or the folder in Positron). `.Rprofile` creates the standard folders and activates renv; run `renv::restore()` if prompted.
2. Optional, to use the real register tables: create `.Renviron` in the project folder (gitignored, never commit it) with one line, then restart R. Without it, the code uses dummy register data.
   ```
   KI_TB_REGISTER_TABLES=<path to your local KI-TB-epirev outputs>/<run>/tables
   ```
3. Run in order:
   ```r
   source("R/01_load_data.R")    # load all sources -> data-processed/sa_inputs.qs2
   source("R/02_tidy_data.R")    # analysis tables  -> data-processed/sa_tidy.qs2
   source("R/03_run_outputs.R")  # every output -> outputs/ (figures, tables, explore-who, package)
   ```
4. After a pull you can usually run just 02 and 03. Run 01 again when the pull changes `R/01_load_data.R` or the loaders in `R/functions_all.R`, when your register tables change, or to refresh the WHO downloads (delete `data-processed/cache/` first; downloads are cached). The `04_` scripts are optional helpers, run only when needed.

## Data rules

| Route | Used for | Where |
|---|---|---|
| Download in code | Sources with a stable URL (WHO Global TB database on GitHub) | Cached in `data-processed/cache/` (gitignored) |
| Commit | Small public files downloaded or transcribed by hand (GBD extracts, census table, STEPS and HIES tables) | `data-raw/<source>/`, each with a `PROVENANCE.md` |
| Local only | Non-public NTP/MHMS data, including the aggregate register tables | Outside the repo; path in `.Renviron`. Dummy copies with the same structure in `data-raw/dummy-register/` |

- **No patient-level or register data in this repository, ever** (project rule D-006). Register data does not go into AI tools unless MHMS approves and the tool is zero-retention.
- All generated outputs are gitignored, so nothing built from register data can be committed. Outputs go to fixed subfolders of `outputs/` (figures, tables, explore-who, package), overwritten each run; `outputs/README.md` records which register tables and other inputs were used.
- WHO figures always name the report round (decision D-012).

## Layout

```
.Rprofile                      folders + renv bootstrap (base R only)
AGENTS.md, CLAUDE.md           standards for contributors and AI agents
R/
  functions_all.R              constants, loaders for every source
  01_load_data.R               load all sources
  02_tidy_data.R               build the analysis tables
  03_output_functions.R        plot and table functions, theme (incl. WHO data figures build_x_*/plot_x_*)
  03_run_outputs.R             console runner: writes all outputs, including the figure package
  04_make_dummy_register.R     auxiliary: rebuild dummy register tables
  04_check_register_schema.R   auxiliary, local only: print real table structure (no numbers)
quarto/                        figure package source (ki_tb_figure_package.qmd)
data-raw/                      committed public inputs (see data-raw/README.md)
data-processed/, outputs/, figures/, reports/   generated, gitignored
```

## SA outputs

| ID | SA section | Output | Data | Status |
|---|---|---|---|---|
| F-a | 5 | Notified TB vs WHO (2026 and 2025 rounds) and GBD 2023 estimated incidence, 95% UI; Nanikai pilot (Q4 2022) and PEARL ACF (from April 2023) marked | WHO, GBD | Done |
| F-b | 5 | Island CNR vs census crowding and population density; division CNR vs HIES median expenditure | Register, census, HIES | Code aligned to real tables (register "south tarawa" includes Betio, so census Betio is merged into it) |
| F-c | 5 | STEPS 2015-16 risk factor prevalence (FAO undernourishment for undernutrition) beside WHO (% of incident TB) and GBD 2023 (% of TB deaths) attributable fractions | STEPS, GBD, WHO | Done; STEPS values to verify against the full report |
| F-d | 5, 9 | Child share (0-9 by South Tarawa and outer islands; national 0-14 vs WHO expected child share) and bacteriological confirmation | Register (plot_trend_child, plot_trend_bc, by_age_sex_year), WHO | Code aligned to real tables |
| Register vs WHO | 12 | Register against WHO for the same counts (new and relapse, relapses, bacteriologically confirmed, extrapulmonary, children) | Register (case_type_year, by_bact_site_year, by_age_sex_year), WHO | Done |
| Age vs estimates | 5 | Notified / estimated incidence by broad age: GBD 2023 (2000-2023) and WHO (2025 round 2000-2024 from the report code repository; 2026 round latest year) | Register (by_age_sex_year), GBD, WHO | Done |
| WHO programme counts | 7 | Screening yield, contacts evaluated, short TPT and Xpert tests reported to WHO, with the year WHO began collecting each and years not reported | WHO | Done |
| Monthly registrations | 7 | Monthly registrations with 12-month average and a month-by-year seasonality grid | Register (plot_trend_monthly) | Exploratory |
| Diabetes by age | 8 | GBD % of TB deaths attributable to high fasting glucose by age, beside WHO % of adult incident TB attributable to diabetes | GBD, WHO | Exploratory |
| Annex C | Annex | Data landscape table | `data-raw/landscape/data_landscape.csv` | First draft |

## WHO data figures

`01_load_data.R` downloads the WHO Global TB database files (2026 release from GitHub; laboratory data from the WHO TB data download service, which the GitHub release lacks), and `03_run_outputs.R` writes 16 candidate figures (X01-X16) with their data to `outputs/explore-who/`. They use variables Kiribati reports every year that rarely reach WHO reports (Xpert tests, rifampicin testing, contacts and TPT, screening yield, relapse basis, outcomes, HIV testing, budget and spending, lab capacity) plus a Pacific peer comparison, and each subtitle says whether the pattern looks like a reporting artefact, a signal, a gap or a strength. They are candidates to choose from, not SA figures. Public WHO data only.

## Interactive figure package

One self-contained HTML file with every figure, in three numbered sections (1 main figures, 2 WHO Global TB data, 3 additional exploration), with hover tooltips, highlighting and save-as-PNG (ggiraph), sections and short notes. It opens offline in any browser. It contains register-based figures, so it is rendered locally and shared only with the team covered by MHMS data access agreements; never commit or publish it.

`03_run_outputs.R` renders it last, to `outputs/package/ki_tb_figure_package.html`. Needs Quarto (bundled with recent RStudio; otherwise https://quarto.org) and the ggiraph package (`renv::install("ggiraph")`, then `renv::snapshot()`).

## Related

- Register analysis pipeline (restricted): `jzhill/KI-TB-epirev`.
- Document register and full provenance of every source: the consultancy's project files (not in this repo).

## Licence

Code: MIT (see `LICENSE`). Data files keep their original terms (see each `PROVENANCE.md`).
