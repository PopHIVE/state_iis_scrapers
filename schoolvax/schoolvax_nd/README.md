# schoolvax_nd (North Dakota — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_nd` to `schoolvax/schoolvax_nd`.

- **Verified Source**: North Dakota Health and Human Services (NDHHS) — Annual School Immunization Survey
- **URL**: https://www.hhs.nd.gov/immunizations/coverage-rates
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported North Dakota School Immunization Survey assessing vaccine coverage and medical, religious, and personal belief exemptions across Kindergarten, Grade 7, and Grade 11 by county (`rk = d9248c9f-d4b0-4b82-8792-3a72167368b7`), distinct from population-level NDIIS registry cohort surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_nd', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_nd', project_dir = 'schoolvax')
```
