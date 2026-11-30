# schoolvax_me (Maine — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_me` to `schoolvax/schoolvax_me`.

- **Verified Source**: Maine Center for Disease Control and Prevention (MeCDC) — Annual School Immunization Assessment
- **URL**: https://www.maine.gov/dhhs/mecdc/infectious-disease/immunization/publications/index.shtml
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported immunization compliance and exemption assessment across Maine schools (Kindergarten, Grade 7, and Grade 12), distinct from population-level ImmPact IIS registry data.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_me', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_me', project_dir = 'schoolvax')
```
