# iis_mt (Montana — imMTrax Routine & COVID-19 Immunizations)

- **Verified State IIS Source**: Montana Department of Public Health and Human Services (DPHHS) — Montana Immunization Information System (`imMTrax`)
- **Routine Coverage Reports**: Official MT DPHHS county-level routine childhood (`24-35 Months`) and adolescent (`13 Years`) `imMTrax` coverage reports (excluding CDC NIS / NIS-Teen benchmark rows).
- **Respiratory Coverage**: Official MT DPHHS COVID-19 `imMTrax` ArcGIS FeatureServer (all 56 Montana counties + statewide monthly time series).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check("iis_mt", project_dir = ".")
dcf::dcf_process("iis_mt", project_dir = ".")
```
