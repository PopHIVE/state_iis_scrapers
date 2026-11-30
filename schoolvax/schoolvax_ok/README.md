# schoolvax_ok (Oklahoma — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Split from `data/iis_ok` to `schoolvax/schoolvax_ok`.

- **Verified Source**: Oklahoma State Department of Health (OSDH) — Annual Kindergarten Immunization Survey
- **URL**: https://oklahoma.gov/health/services/personal-health/immunizations/immunization-data.html
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Kindergarten immunization compliance and exemption survey by county, distinct from population-level OSIIS registry data (`data/iis_ok`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ok', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ok', project_dir = 'schoolvax')
```
