# iis_ca (California — CAIR2 COVID-19, Seasonal Influenza & Mpox Immunizations)

- **Verified State IIS Source**: California Department of Public Health (CDPH) — **California Immunization Registry (`CAIR2`)** via CalHHS Open Data Portal (`data.chhs.ca.gov`)
- **Datasets Ingested**:
  1. **County & Statewide COVID-19 Vaccinations (`vaccine-progress-dashboard`)**: Monthly county (`06001`–`06115`, all 58 counties) and statewide (`06`) COVID-19 doses administered, cumulative all-time doses, 1+ dose recipients, primary-series recipients, and seasonal updated COVID-19 vaccine recipients (`2020-12` through present) -> `standard/data_covid_county.csv.gz`.
  2. **Weekly Statewide COVID-19 & Seasonal Influenza Doses by Age (`respiratory-virus-dashboard`)**: Pure CAIR2 weekly and season-cumulative COVID-19 and seasonal influenza vaccine doses plus CA DOF P-3 population projections across age cohorts (`All`, `0-4 yrs`, `5-17 yrs`, `<18 yrs`, `18-64 yrs`, `>64 yrs`, `2024-07` through present). CDC NIS survey-rescaled coverage columns (`COV_VAX_COVERAGE`, `FLU_VAX_COVERAGE`) are strictly excluded -> `standard/data_respiratory_weekly.csv.gz`.
  3. **Bi-Weekly County & Statewide Mpox (`JYNNEOS`) Vaccinations (`cdph-mpox-dashboard-data`)**: Cumulative provider doses administered and 1+ dose recipients across all 58 counties (aggregating independent city LHJs Berkeley into Alameda `06001` and Long Beach + Pasadena into Los Angeles `06037`) and statewide overall + by age cohort -> `standard/data_mpox.csv.gz`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_ca', project_dir = '.')
dcf::dcf_process('iis_ca', project_dir = '.')
```
