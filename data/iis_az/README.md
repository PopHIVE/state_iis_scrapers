# iis_az (Arizona — ASIIS Respiratory Immunizations)

- **Verified State IIS Source**: Arizona Department of Health Services (AZDHS) — Arizona State Immunization Information System (ASIIS) Respiratory Season Immunization Dashboard
- **URL**: https://www.azdhs.gov/preparedness/epidemiology-disease-control/immunization/index.php#data-dashboards
- **Note**: Annual Child Care, Kindergarten, and Grade 6 Immunization Data Reports (IDR) school survey data were separated into `schoolvax/schoolvax_az`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_az', project_dir = '.')
dcf::dcf_process('iis_az', project_dir = '.')
```
