# iis_hi (Hawaii — HIR / HiSIS COVID-19 Vaccination Summary)

- **Verified State IIS Source**: Hawaii State Department of Health (HDOH), Disease Outbreak Control Division — Hawaii Immunization Registry (`HIR` / `HiSIS`)
- **URL**: https://public.tableau.com/views/HawaiiCOVID-19VaccinationSummary/SUMMARY
- **Coverage**: Statewide (`15`) weekly administration time series (`2020-11-29` through `2025-06-11`), 9 age cohorts (`6mo-4` through `75+`), and all 4 reporting Hawaii counties (`15001` Hawaii, `15003` Honolulu, `15007` Kauai, `15009` Maui).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check("iis_hi", project_dir = ".")
dcf::dcf_process("iis_hi", project_dir = ".")
```
