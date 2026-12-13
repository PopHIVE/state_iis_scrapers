# iis_va (Virginia — VIIS Childhood & Respiratory Immunizations)

- **Verified State IIS Source**: Virginia Department of Health (VDH), Virginia Immunization Information System (VIIS), published on data.virginia.gov (CKAN).
- **Childhood immunization** (`standard/data_childhood.csv.gz`, `standard/data_childhood_demographic.csv.gz`)
  - **Dataset**: https://data.virginia.gov/dataset/vdh_gcp_t_pud_childhood_immunization
  - **Coverage**: MMR (1+ & 2), varicella (1+ & 2), hepatitis A (1+ & 2), hepatitis B (birth dose & series), Hib, PCV, rotavirus, DTaP (+ up to date) and polio (+ up to date).
  - **Ages and geography**: ages 2, 5 and 7 years for 133 localities and the State. Statewide breakdowns by race/ethnicity and by sex are in the demographic file.
  - **Method**: Numerators are VIIS doses. Denominators are Census Population Estimates Program estimates.
  - **Caveats**: VDH top-codes rates at `>=95`, which is stored as `95`. Counts of 1–9 are suppressed and stored as missing. Health districts are dropped because they are not county-equivalents.
  - **Snapshots**: VDH publishes only the current week (refreshed on Tuesdays). Each snapshot is kept as `raw/va_childhood_immunization_{date}.csv.gz`, and the standard files are rebuilt from all of them.
- **Respiratory** (`standard/data.csv.gz`, `standard/data_race_ethnicity.csv.gz`)
  - **Coverage**: COVID-19 and influenza vaccination by locality, age, sex and race/ethnicity, from the VDH "COVID-19 vaccine population metrix" resource on data.virginia.gov.
  - **Known issue (not corrected here)**: rate scales differ between snapshots. The 2024-09-10 snapshot has percent strings such as `2.6%`, which parse as missing; 2025 snapshots are proportions; some race/ethnicity rates exceed 100; and the latest snapshot's rates are all zero. Check scales before using the rate columns.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_va', project_dir = '.')
dcf::dcf_process('iis_va', project_dir = '.')
```
