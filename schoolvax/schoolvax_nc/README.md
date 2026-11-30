# schoolvax_nc (North Carolina — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_nc` to `schoolvax/schoolvax_nc`.

- **Verified Source**: North Carolina Department of Health and Human Services (NCDHHS) — Annual Kindergarten Immunization Compliance Survey
- **URL**: https://www.dph.ncdhhs.gov/programs/epidemiology/immunization/data/kindergarten-dashboard
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported North Carolina Kindergarten Immunization Compliance Survey assessing day-30 vaccine compliance, provisional enrollment, and medical/religious exemptions across all 100 counties, distinct from population-level NCIR registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_nc', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_nc', project_dir = 'schoolvax')
```
