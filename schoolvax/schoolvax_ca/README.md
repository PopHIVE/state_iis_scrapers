# schoolvax_ca (California — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_ca` to `schoolvax/schoolvax_ca`.

- **Verified Source**: California Department of Public Health (CDPH) — Annual Kindergarten School Immunization Assessment
- **URL**: https://data.chhs.ca.gov/dataset/school-immunizations-in-kindergarten-by-academic-year
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual California School Immunization Law Assessment of enrolled kindergarteners reported by schools each fall (Shots for School), distinct from population-level CAIR2 IIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ca', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ca', project_dir = 'schoolvax')
```
