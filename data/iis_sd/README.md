# iis_sd (South Dakota — SDIIS Childhood, Adolescent & Influenza Immunizations)

- **Verified State IIS Source**: South Dakota Department of Health, South Dakota Immunization Information System (SDIIS). Data come from the Tableau Public dashboards linked at https://doh.sd.gov/health-data-reports/data-dashboards/childhood-immunization-data-dashboard/
- **Routine** (`standard/data_routine.csv.gz`)
  - **24 months**: the 7-vaccine series, plus single antigens (MMR, DTaP, polio, Hib, hepatitis B, varicella, PCV) for 66 counties. The antigens are pulled through the map's `Select Vaccine` parameter. The dashboard does not state dose thresholds, and the "All Counties" aggregate is excluded.
  - **Adolescents**: 13- and 17-year-old county maps, plus HPV yearly comparisons.
  - **Excluded**: CDC NIS-Child benchmark values. School audit data are in `schoolvax/schoolvax_sd`.
- **Respiratory** (`standard/data_respiratory.csv.gz`): the SDIIS adult influenza vaccination table.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_sd', project_dir = '.')
dcf::dcf_process('iis_sd', project_dir = '.')
```
