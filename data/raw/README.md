# data/raw

Small, public files that can only be downloaded by hand, committed exactly as received. Each folder has a `PROVENANCE.md` (source, date, terms, register ID, checksum). Never edit these files: clean or reshape them in code.

| Folder | Register | What |
|---|---|---|
| `ihme-gbd/` | D353 | IHME GBD 2023 TB estimates and risk-attributable burden (zips) |
| `who-gtb-2025round/` | D102 | WHO burden estimates from the 2025 report round, for comparison with the current round |
| `nso-census/` | D301 | 2020 census island profile table |
| `steps/` | D114 | STEPS 2015-16 fact sheet values, transcribed (TB-relevant indicators) |

Not here, by design:
- **WHO current round, and WHO attributable cases (2025 round, `rf.rda`):** downloaded in code from GitHub (`R/01_who_gtb.R`) into `data/cache/` (gitignored).
- **NTP register tables:** non-public; read from a local folder only (`R/04_register.R`). Dummy versions are in `data/dummy/register/`.
