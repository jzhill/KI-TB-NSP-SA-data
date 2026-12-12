# Kiribati 2020 Population and Housing Census, island profile table (register D301)

- **What:** `census2020_island_profile_D301.xlsx` (renamed from `island-profile-table-final.xlsx`; content unedited). One sheet per island with 2015 and 2020 population, land area, density, private households, persons in private households, average household size, age groups, labour force and education.
- **Source:** Kiribati National Statistics Office, https://nso.gov.ki/download/146/2020-census/1931/island-profile-table-final.xlsx (posted 18 Nov 2021). Downloaded 2026-12-11 by Claude (Kiribati government sources thread).
- **Copied from:** the consultancy's project files (raw data folder), where the full extract note is kept.
- **Terms:** public government statistics; cite KNSO.
- **Read by:** `load_census_islands()` in `R/functions_all.R`.
- **Caveats:** the published average household size is rounded to a whole number, so the code derives `persons_per_household` instead. Some islands look implausible and need checking against the census report (D300) before use: Aranuka 13.4 and Makin 7.5 persons per household in 2020.
- **SHA-256:** `8494e0f5…`
