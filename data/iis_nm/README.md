# iis_nm (New Mexico — NMSIIS Childhood, MMR & Influenza Immunizations)

- **Verified State IIS Source**: New Mexico Department of Health (NMDOH) Immunization Program, county reports from the New Mexico Statewide Immunization Information System (NMSIIS).
- **Routine and respiratory** (`standard/data_routine.csv.gz`, `standard/data_respiratory.csv.gz`)
  - **Coverage**: NMSIIS county PDF reports for ages 0–18: the 4:3:1:3:3:1:4 series and influenza.
  - **Source**: https://www.nmhealth.org/about/phd/idb/imp/data/
- **MMR** (`standard/data_mmr.csv.gz`)
  - **Dashboard**: NMDOH measles coverage rate dashboard (Power BI), https://www.nmhealth.org/about/phd/idb/imp/imdas/
  - **Coverage**: at least one dose and two doses of MMR for 33 counties and 6 published age groups (`1-4`, `4-6`, `6-12`, `12-18`, `1-18`, `18+` years).
  - **Method**: NMSIIS supplies both the vaccination records and the population denominators.
  - **Snapshots**: the dashboard shows only the current snapshot. Each one is stored as `raw/nm_measles_coverage_{date}.csv.gz`, with time set to the dataset refresh date.
- **Note**: student exemption data are in `schoolvax/schoolvax_nm`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_nm', project_dir = '.')
dcf::dcf_process('iis_nm', project_dir = '.')
```
