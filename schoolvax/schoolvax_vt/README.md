# schoolvax_vt (Vermont — School & Child Care Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Split from `data/iis_vt` to `schoolvax/schoolvax_vt`.

- **Verified Source**: Vermont Department of Health (VDH) — Annual School, Child Care, and College Vaccination Survey
- **URL**: https://www.healthvermont.gov/stats/surveillance-reporting-topic/school-vaccination-data
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school- and facility-reported Child Care, Kindergarten, and K-12 immunization compliance, provisional admittance, and exemption survey by county, distinct from population-level VT IMR registry data (`data/iis_vt`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_vt', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_vt', project_dir = 'schoolvax')
```
