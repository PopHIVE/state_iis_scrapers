# schoolvax_ks (Kansas — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_ks` to `schoolvax/schoolvax_ks`.

- **Verified Source**: Kansas Department of Health and Environment (KDHE) — Annual Kindergarten Immunization Survey
- **URL**: https://www.kdhe.ks.gov/2016/Kindergarten-Immunization-Data
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Kindergarten Immunization Survey and 30-student record sample conducted across public and private schools by KDHE, distinct from KSWebIZ IIS registry data.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ks', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ks', project_dir = 'schoolvax')
```
