# schoolvax_pa (Pennsylvania — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Split from `data/iis_pa` to `schoolvax/schoolvax_pa`.

- **Verified Source**: Pennsylvania Department of Health (PA DOH) — Annual School Immunization Survey / School Immunization Law Report (SILR)
- **URL**: https://www.pa.gov/agencies/health/programs/immunizations/rates
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported immunization coverage and medical/religious/philosophical exemption survey for Kindergarten, Grade 7, and Grade 12 by county, distinct from population-level PA-SIIS registry data (`data/iis_pa`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_pa', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_pa', project_dir = 'schoolvax')
```
