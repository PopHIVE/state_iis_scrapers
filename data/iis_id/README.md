# iis_id (Idaho — IRIS COVID-19 Vaccine Data Dashboard)

- **Verified State IIS Source**: Idaho Department of Health and Welfare (IDHW), Division of Public Health — State of Idaho Immunization Reminder Information System (`IRIS`)
- **URL**: https://public.tableau.com/views/COVID-19VaccineDataDashboard/VaccineUptakeIdahoIIS
- **Coverage**: All 44 Idaho counties (`16001`–`16087`), statewide (`16`) daily cumulative administration time series (`2020-12-14` through `2025-05-15`), and 16 granular age cohorts (`0-4` through `85+`, `0-17`, `18-64`, `65+`, and `All`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check("iis_id", project_dir = ".")
dcf::dcf_process("iis_id", project_dir = ".")
```
