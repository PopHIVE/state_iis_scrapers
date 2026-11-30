# iis_co (Colorado — CIIS Routine & Respiratory Immunizations)

- **Verified State IIS Source**: Colorado Department of Public Health and Environment (CDPHE) — Colorado Immunization Information System (CIIS)
- **URL**: https://cdphe.colorado.gov/immunization-data-and-reports
- **Note**: Annual School and Child Care Immunization Data Reporting (SCCIDR) survey data were separated into `schoolvax/schoolvax_co`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_co', project_dir = '.')
dcf::dcf_process('iis_co', project_dir = '.')
```
