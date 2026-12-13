# iis_dc (District of Columbia — DC Immunization Registry MMR & COVID-19)

- **Verified State IIS Source**: DC Health, DC Immunization Registry (DOCIIS).
- **MMR** (`standard/data_mmr.csv.gz`)
  - **Source**: the monthly *MMR Vaccine Dashboard* PDFs listed at https://dchealth.dc.gov/publication/mmr-vaccination-rates-dc
  - **Coverage**: MMR 2+ doses at age 5, District-wide and by race, ethnicity and sex, from `2026-02-01`.
  - **Method**: DC Health estimates the population from students enrolled in DC schools.
  - **Not kept**: ward rates (wards are not county-equivalents) and the "DC Residents" count (the dashboard doesn't say whether it is the numerator or the denominator).
  - **Transcription**: most editions are image-only PDFs. Their values are hand-transcribed in `raw/dc_mmr_dashboard_values.csv.gz`, one row per value, keyed by PDF file name and marked `manual` or `pdf_text`.
  - **New editions**: each run checks the listing page. A new PDF with a text layer gets its overall rate added automatically. An image-only PDF raises a warning until its values are added to the CSV.
- **COVID-19** (`standard/data.csv.gz`): ward coverage and demographics from DC GIS ArcGIS FeatureServers (archived `2023-07`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_dc', project_dir = '.')
dcf::dcf_process('iis_dc', project_dir = '.')
```
