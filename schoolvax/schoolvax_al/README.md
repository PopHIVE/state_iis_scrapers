# schoolvax_al (Alabama — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_al` to `schoolvax/schoolvax_al`.

- **Verified Source**: Alabama Department of Public Health (ADPH) — Annual School Entry Immunization Survey
- **URL**: https://www.alabamapublichealth.gov/immunization/school-entry-survey.html
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Certificate of Immunization (COI) compliance and medical/religious exemption survey (Kindergarten by county), distinct from population-level ImmPRINT IIS registry data.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_al', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_al', project_dir = 'schoolvax')
```
