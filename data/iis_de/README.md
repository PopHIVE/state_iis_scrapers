# iis_de (Delaware — DelVAX Respiratory Immunizations)

- **Verified State IIS Source**: Delaware Division of Public Health (DPH) — DelVAX Immunization Information System via Delaware Open Data / My Healthy Community (`db7v-avfm`, `pj9y-zapu`, `qdtp-irfz`)
- **URL**: https://data.delaware.gov/d/db7v-avfm
- **Note**: Delaware DPH Annual Kindergarten School Immunization Survey PDF data were separated into `schoolvax/schoolvax_de`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_de', project_dir = '.')
dcf::dcf_process('iis_de', project_dir = '.')
```
