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
   source("R/03_run_outputs.R")  # figures, tables -> outputs/<yymmdd>_<register_ref>/
   ```

## Data rules

| Route | Used for | Where |
|---|---|---|
| Download in code | Sources with a stable URL (WHO Global TB database on GitHub) | Cached in `data-processed/cache/` (gitignored) |
| Commit | Small public files downloaded or transcribed by hand (GBD extracts, census table, STEPS and HIES tables) | `data-raw/<source>/`, each with a `PROVENANCE.md` |
| Local only | Non-public NTP/MHMS data, including the aggregate register tables | Outside the repo; path in `.Renviron`. Dummy copies with the same structure in `data-raw/dummy-register/` |

- **No patient-level or register data in this repository, ever** (project rule D-006). Register data does not go into AI tools unless MHMS approves and the tool is zero-retention.
- All generated outputs are gitignored, so nothing built from register data can be committed. Output folders are named by register source (`<yymmdd>_dummy-register` or `<yymmdd>_<epirev run>`).
- WHO figures always name the report round (decision D-012).

## Layout

```
.Rprofile                      folders + renv bootstrap (base R only)
AGENTS.md, CLAUDE.md           standards for contributors and AI agents
R/
  functions_all.R              constants, loaders for every source
  01_load_data.R               load all sources
  02_tidy_data.R               build the analysis tables
  03_output_functions.R        plot and table functions, theme
  03_run_outputs.R             console runner: writes all outputs
  04_make_dummy_register.R     auxiliary: rebuild dummy register tables
  04_check_register_schema.R   auxiliary, local only: print real table structure (no numbers)
data-raw/                      committed public inputs (see data-raw/README.md)
data-processed/, outputs/, figures/, reports/   generated, gitignored
```

## SA outputs

| ID | SA section | Output | Data | Status |
|---|---|---|---|---|
| F-a | 5 | Notified TB vs WHO (2026 and 2025 rounds) and GBD 2023 estimated incidence, 95% UI; Nanikai pilot (Q4 2022) and PEARL ACF (from April 2023) marked | WHO, GBD | Done |
| F-b | 5 | Island CNR vs census crowding; division CNR vs HIES median expenditure | Register, census, HIES | Code aligned to real tables (register "south tarawa" includes Betio, so census Betio is merged into it) |
| F-c | 5 | STEPS 2015-16 risk factor prevalence beside WHO (% of incident TB) and GBD 2023 (% of TB deaths) attributable fractions | STEPS, GBD, WHO | Done; STEPS values to verify against the full report |
| F-d | 5, 9 | Child share (0-9 by South Tarawa and outer islands; national 0-14 vs WHO expected child share) and bacteriological confirmation | Register (plot_trend_child, plot_trend_bc, by_age_sex_year), WHO | Code aligned to real tables |
| Annex C | Annex | Data landscape table | `data-raw/landscape/data_landscape.csv` | First draft |

## Related

- Register analysis pipeline (restricted): `jzhill/KI-TB-epirev`.
- Document register and full provenance of every source: the consultancy's project files (not in this repo).

## Licence

Code: MIT (see `LICENSE`). Data files keep their original terms (see each `PROVENANCE.md`).
