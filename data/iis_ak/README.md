# iis_ak (Alaska — VacTrAK Coverage Reports & COVID-19)

- **Verified State IIS Source**: Alaska Department of Health, VacTrAK (Alaska's immunization information system).
- **Routine** (`standard/data_routine.csv.gz`)
  - **Source**: the quarterly *Alaska Vaccination Coverage Report* PDFs (`2024 Q2`, `2025 Q3`, `2025 Q4`, `2026 Q1`, `2026 Q3`), stored in `raw/ak_vactrak_q{N}_{YYYY}.pdf`. Each report also gives the previous quarter's statewide value, which adds `2024 Q1`.
  - **Coverage by age**:
    - `19-35m`: 7-vaccine series and its antigens, including 1 MMR.
    - `5-6y`: kindergarten series and its antigens, including 2 MMR. This is a registry measure, not the school survey.
    - `13-17y`: HPV and MenACWY; the `2024 Q2` edition also has Tdap and the adolescent series.
    - Adults: Tdap (`18+`), zoster (`50+`) and pneumococcal (`65+` in 2024, `50+` from 2025).
  - **Geography**: State, Anchorage (Municipality, `02020`) and Mat-Su (Matanuska-Susitna Borough, `02170`). The five multi-borough public health regions are dropped.
  - **Parsing**: tables are read by word coordinates, because the text layout scrambles row labels in some editions.
  - **Maintenance**: report URLs change every quarter and there is no index page. Add each new report's URL to `ak_report_urls` in `ingest.R`.
- **Respiratory** (`standard/data_respiratory.csv.gz`): COVID-19 vaccination by borough and statewide, from VacTrAK ArcGIS hosted tables.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_ak', project_dir = '.')
dcf::dcf_process('iis_ak', project_dir = '.')
```
