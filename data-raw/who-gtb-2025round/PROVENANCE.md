# WHO TB burden estimates, 2025 report round (register D102)

- **What:** `estimates_2025round_extranet_2026-12-11.csv`, WHO TB burden estimates for all countries as published with the Global TB Report 2025 (data to 2024). Unedited.
- **Why committed:** WHO re-estimates the whole series each round, and the 2025 round is no longer on GitHub as CSV. Keeping it shows how the Kiribati estimates changed between rounds (for example 2022 incidence: 588 per 100,000 in the 2025 round, 797 in the 2026 round).
- **Source:** WHO extranet endpoint `https://extranet.who.int/tme/generateCSV.asp?ds=estimates`, downloaded 2026-12-11 by Claude (thread "Find WHO and global TB data for Kiribati"). This endpoint will move to the 2026 round, so do not re-download over this file.
- **Copied from:** the consultancy's project files (raw data folder), where the full extract note is kept.
- **Terms:** WHO data policy (public data), https://www.who.int/about/policies/publishing/data-policy
- **SHA-256:** `6849d50d…`

The current round (2026 report) is not stored here: `R/01_load_data.R` downloads it from https://github.com/GTB-TME/gtbreport2026 (`gtb_database/`, snapshot 2026-08-25) into `data/cache/`.

## Age-sex estimates, 2025 round, Kiribati only

- **What:** `estimates_age_sex_2025round_KIR_extranet_2026-12-13.csv`, WHO estimated incidence by age group and sex (and risk-factor attributable cases) for Kiribati, year 2024, as published with the Global TB Report 2025. Kiribati rows of the all-country file, otherwise unedited.
- **Why committed:** WHO publishes age-specific estimates for the latest year only, so each round adds one year. The 2026 round (year 2025) is downloaded from GitHub; this file keeps the 2025 round (year 2024).
- **Source:** WHO extranet endpoint `https://extranet.who.int/tme/generateCSV.asp?ds=estimates_age_sex`, downloaded 2026-12-13 by Claude. Same caution as above: the endpoint will move to the 2026 round.
- **Terms:** WHO data policy (public data).
- **SHA-256:** `eab278f9…`
