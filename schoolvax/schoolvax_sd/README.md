# schoolvax_sd (South Dakota — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Split from `data/iis_sd` to `schoolvax/schoolvax_sd`.

- **Verified Source**: South Dakota Department of Health (SD DOH) — Annual School Immunization Audit / Survey Dashboard
- **URL**: https://doh.sd.gov/health-data-reports/data-dashboards/school-immunization-data-dashboard/
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Kindergarten and Grade 6 immunization audit and exemption survey by county, distinct from population-level SDIIS registry data (`data/iis_sd`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_sd', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_sd', project_dir = 'schoolvax')
```
