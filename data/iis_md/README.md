# iis_md (Maryland — ImmuNet COVID-19 Immunizations)

- **Verified State IIS Source**: Maryland Department of Health (MDH) — ImmuNet Immunization Information System via Maryland Open Data Portal (`4ibg-xizv`, `6j26-vi5v`)
- **URL**: https://opendata.maryland.gov/d/4ibg-xizv
- **Note**: Annual MDH Kindergarten Vaccine Coverage Survey reports were separated into `schoolvax/schoolvax_md`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_md', project_dir = '.')
dcf::dcf_process('iis_md', project_dir = '.')
```
