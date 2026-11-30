# iis_ks (Kansas — KSWebIZ Seasonal Influenza & COVID-19 Immunization Dashboards)

- **Verified State IIS Source**: Kansas Department of Health and Environment (KDHE) — Kansas Immunization Information System (`KSWebIZ`, mandatory reporting under K.S.A. 65-2886a)
- **URL (Seasonal Influenza)**: https://kshealthdata.kdhe.ks.gov/t/KDHE/views/Fludb-StateView1/db-Overview
- **URL (COVID-19 Coverage)**: https://kshealthdata.kdhe.ks.gov/t/KDHE/views/COVID-19VaccineDashboard/LandingPage
- **Coverage**: All 105 Kansas counties (`20001`–`20209`) and statewide (`20`) across 8 influenza seasons (`2019-20` through `2026-27`, including monthly statewide trajectories and age cohorts) and 6 COVID-19 vaccine formulas/seasons (`Pandemic Monovalent` through `2026-27`, including weekly statewide trajectories and age cohorts).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check("iis_ks", project_dir = ".")
dcf::dcf_process("iis_ks", project_dir = ".")
```
