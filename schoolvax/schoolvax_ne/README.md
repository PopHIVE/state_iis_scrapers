# schoolvax_ne (Nebraska — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_ne` to `schoolvax/schoolvax_ne`.

- **Verified Source**: Nebraska Department of Health and Human Services (DHHS) — Annual School Immunization Survey (SIS)
- **URL**: https://dhhs.ne.gov/Pages/Public-Data-Dashboards.aspx
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Mandatory annual public and private school compliance and exemption survey (SIS_Snowflake) under Neb. Rev. Stat. 79-217..223, distinct from NESIIS registry data.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ne', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ne', project_dir = 'schoolvax')
```
