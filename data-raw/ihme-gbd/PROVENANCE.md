# IHME GBD 2023 extracts (register D353)

- **What:** TB estimates for Kiribati and Pacific comparators, and TB burden attributable to risk factors. Four zips, exactly as downloaded (not unzipped or edited). Code reads the CSV inside each zip directly (`read_gbd_zip()` in `R/functions_all.R`).
- **Source:** IHME GBD Results tool, https://vizhub.healthdata.org/gbd-results/ (free login). Downloaded by Jeremy Hill, 2026-12-11. `gbd-tb-risks-individual-kiribati.zip` was supplied by IHME after a data request (2026-12-11).
- **Copied from:** the consultancy's project files (raw data folder), where the full extract note is kept.
- **Terms:** IHME free-of-charge non-commercial user agreement; cite as in `citation.txt`.
- **Citation:** Global Burden of Disease Collaborative Network. Global Burden of Disease Study 2023 (GBD 2023) Results. Seattle, United States: Institute for Health Metrics and Evaluation (IHME); 2024.

| File | Contents |
|---|---|
| `gbd-tb-kiribati.zip` | Kiribati: deaths, DALYs, YLLs, YLDs, incidence, prevalence (number and rate), TB causes incl. LTBI, GBD age groups, by sex, 1980/1990-2023 |
| `gbd-tb-pacific.zip` | TB incidence, prevalence, deaths for 8 Pacific countries, Oceania and Global, 1990-2023 |
| `gbd-tb-risks-kiribati.zip` | TB deaths and DALYs attributable to all risk factors combined |
| `gbd-tb-risks-individual-kiribati.zip` | The same for smoking, alcohol, high fasting plasma glucose, high BMI |

**Caveats:** GBD "Tuberculosis" prevalence includes latent infection. GBD 2023 attributes no TB burden to undernutrition (use WHO's estimate). WHO estimates remain the headline source (decision D-012).

SHA-256: kiribati `0c1c783b…`, pacific `3ef3b427…`, risks `ce2dd9d9…`, risks-individual `fce07679…`.
