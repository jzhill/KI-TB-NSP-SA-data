# KI-TB-NSP-SA-data

Integrated data analysis for the situation analysis (SA) of the Kiribati Tuberculosis National Strategic Plan 2027-2030. The code brings together WHO, GBD, census, survey and NTP register data to produce the integrated figures and tables in the SA draft (structure v3), and is meant to grow into the data layer for a Kiribati TB data dashboard.

## Quick start (RStudio)

1. Pull the repo and open `KI-TB-NSP-SA-data.Rproj`.
2. First time only, set up the package library with renv:
   ```r
   install.packages("renv")
   renv::init(bare = TRUE)
   renv::install(c("dplyr", "tidyr", "readr", "stringr", "purrr", "tibble",
                   "forcats", "ggplot2", "scales", "readxl", "here", "knitr",
                   "patchwork"))
   renv::snapshot()   # writes renv.lock: commit it
   ```
   After that, `renv::restore()` on any other machine.
3. To use the real register tables, create a file called `.Renviron` in the project folder (it is gitignored) with one line, then restart R:
   ```
   KI_TB_REGISTER_TABLES=C:/Users/jerem/gitR/KI-TB-epirev/outputs/261212_tb_register_mc_21_2025_rec_250403/tables
   ```
   Without it, the code uses dummy register data.
4. `source("run_all.R")`.

## Data rules

Three routes, by type of data:

| Route | Used for | Where |
|---|---|---|
| (a) Download in code | Sources with a stable URL (WHO Global TB database on GitHub) | Cached in `data/cache/` (gitignored) |
| (b) Commit | Small public files downloaded by hand (GBD extracts, census tables, transcribed survey tables) | `data/raw/<source>/` with a `PROVENANCE.md` each |
| (c) Local only | Non-public NTP/MHMS data, including the aggregate register tables | Outside the repo; path in `.Renviron`. Dummy copies with the same structure in `data/dummy/` |

- **No patient-level or register data in this repository, ever** (project rule D-006). Register data does not go into AI tools unless MHMS approves and the tool is zero-retention.
- Outputs built only from public data go to `outputs/public/` and are committed. Anything that uses register data goes to `outputs/local/` (real) or `outputs/dummy/` (dummy), both gitignored. The code chooses the folder; do not move register-based figures into `outputs/public/`.
- WHO figures always name the report round (decision D-012). WHO estimates are the headline source; GBD is shown alongside.

## Layout

```
R/
  00_setup.R               packages, paths, constants (WHO round, ACF years), theme, save_figure()
  01_who_gtb.R             WHO Global TB database (download + read)
  02_gbd.R                 IHME GBD 2023 (read from committed zips)
  03_census.R              2020 census island profile
  04_register.R            register tables: local path or dummy; output folder choice
  make_dummy_register.R    rebuilds data/dummy/register/
  check_register_schema.R  run locally: prints the real tables' column names and labels (no numbers)
  fig_a_incidence.R        F-a
  fig_c_risk_factors.R     F-c
  annex_c_landscape.R      Annex C
data/
  raw/                     committed public files (route b)
  dummy/register/          dummy register tables
  landscape/               data_landscape.csv (source for Annex C)
outputs/
  public/                  committed outputs (public data only)
run_all.R
```

## SA outputs

| ID | SA section | Output | Data | Status |
|---|---|---|---|---|
| F-a | 5 | Notified TB vs WHO (2026 and 2025 rounds) and GBD 2023 estimated incidence, 95% UI, PEARL ACF period shaded | WHO, GBD | Done (`outputs/public/figures/fig_a_*`) |
| F-b | 5 | Subnational CNR against census crowding and HIES poverty | Register, census, HIES | To do |
| F-c | 5 | STEPS 2015-16 risk factor prevalence beside WHO (2025 report, % of incident TB) and GBD 2023 (% of TB deaths) attributable fractions | STEPS (D114), GBD, WHO | Done (`outputs/public/figures/fig_c_*`); STEPS values to verify against D113 |
| F-d | 5, 9 | Child TB share and bacteriological confirmation, South Tarawa vs outer islands, over time | Register | To do |
| Annex C | Annex | Data landscape table | `data/landscape/data_landscape.csv` | First draft |

## Related

- Register analysis pipeline (restricted): `jzhill/KI-TB-epirev`.
- Project files, document register and provenance of every source: Dropbox `31.2608-ki-tb-nsp/` (`04-data/`, `03-document-review/document-review-register.csv`).

## Licence

Code: MIT (see `LICENSE`). Data files keep their original terms (see each `PROVENANCE.md`).
