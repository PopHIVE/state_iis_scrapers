# schoolvax_ma (Massachusetts — School & Childcare Immunization Surveys)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_ma` to `schoolvax/schoolvax_ma`.

- **Verified Source**: Massachusetts Department of Public Health (MDPH) — Annual Childcare/Preschool, Kindergarten, and Grade 7 School Immunization Surveys
- **URL**: https://www.mass.gov/info-details/school-immunizations
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school- and facility-reported immunization coverage surveys for Childcare/Preschool, Kindergarten, and Grade 7 students across Massachusetts counties and statewide, distinct from population-level MIIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ma', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ma', project_dir = 'schoolvax')
```
