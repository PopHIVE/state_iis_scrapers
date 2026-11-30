# iis_ct (Connecticut — CT WiZ Respiratory Immunizations)

- **Verified State IIS Source**: Connecticut Department of Public Health (CT DPH) — CT WiZ Immunization Information System (Socrata `uwzw-z5cm` & Respiratory Viral Disease Surveillance Dashboard)
- **URL**: https://data.ct.gov/d/uwzw-z5cm
- **Note**: Annual CT DPH School Immunization & Exemption Survey datasets (`8kid-pp5k`, `rsry-2bcn`) were separated into `schoolvax/schoolvax_ct`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_ct', project_dir = '.')
dcf::dcf_process('iis_ct', project_dir = '.')
```
