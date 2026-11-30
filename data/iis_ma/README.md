# iis_ma (Massachusetts — MIIS Respiratory Immunizations)

- **Verified State IIS Source**: Massachusetts Department of Public Health (MDPH) — Massachusetts Immunization Information System (MIIS) Respiratory Diseases Immunizations
- **URL**: https://www.mass.gov/info-details/immunizations-for-respiratory-diseases
- **Note**: Annual MDPH Childcare/Preschool, Kindergarten, and Grade 7 School Immunization Surveys were separated into `schoolvax/schoolvax_ma`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_ma', project_dir = '.')
dcf::dcf_process('iis_ma', project_dir = '.')
```
