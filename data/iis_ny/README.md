# iis_ny (New York State — NYSIIS MMR & Respiratory Immunizations)

- **Verified State IIS Source**: New York State Department of Health (NYSDOH), New York State Immunization Information System (NYSIIS). New York City is excluded throughout; it has its own registry (`data/iis_nyc`).
- **MMR** (`standard/data_mmr.csv.gz`)
  - **Page**: NYSDOH "MMR vaccination rates" table, https://www.health.ny.gov/diseases/communicable/measles/vaccine/
  - **Coverage**: percentage of children aged 24–35 months with at least one MMR dose, for 57 counties.
  - **Time**: each edition's "data as of" date. Editions as of `2024-01-01` and `2025-01-01` were recovered from Internet Archive captures. Each run stores the live edition as `raw/ny_mmr_rates_{date}.html.gz`.
  - **Not kept**: the page's "Statewide" row, which excludes NYC.
- **Respiratory** (`standard/data.csv.gz`)
  - **Coverage**: weekly COVID-19 and influenza doses from NYSIIS, https://health.data.ny.gov/resource/xrhr-cy84.csv

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_ny', project_dir = '.')
dcf::dcf_process('iis_ny', project_dir = '.')
```
