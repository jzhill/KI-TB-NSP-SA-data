# data-raw

Small, public files that can only be downloaded by hand, committed exactly as received (or transcribed from a public report). Each source folder has a `PROVENANCE.md` (source, date, terms, register ID, checksum). Never edit source files: clean or reshape them in code.

| Folder | Register | What |
|---|---|---|
| `ihme-gbd/` | D353 | IHME GBD 2023 TB estimates and risk-attributable burden (zips) |
| `who-gtb-2025round/` | D102 | WHO burden estimates from the 2025 report round, for comparison with the current round |
| `nso-census/` | D301 | 2020 census island profile table |
| `steps/` | D114 | STEPS 2015-16 fact sheet values, transcribed (TB-relevant indicators) |
| `hies/` | D349 | HIES 2019-20 expenditure by stratum (Table 63), transcribed |
| `lookup/` | | Island name variants, island-to-division mapping, census row labels, WHO reporting-grid variables, approximate island centroids (`island_coords.csv`: hand-entered to about 0.05 degrees, for distance from South Tarawa only) |
| `landscape/` | | `data_landscape.csv`, the source for SA Annex C |
| `dummy-register/` | | DUMMY register tables (made-up values), built by `R/04_make_dummy_register.R` |

Not here, by design:
- **WHO current round (including attributable cases):** downloaded in code from GitHub by `R/01_load_data.R` into `data-processed/cache/` (gitignored).
- **NTP register tables:** non-public; read from a local folder only (set in `.Renviron`). Only dummy versions are in this repo.
