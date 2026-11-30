# schoolvax_nv (Nevada — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_nv` to `schoolvax/schoolvax_nv`.

- **Verified Source**: Nevada Health Authority (NVHA) — Annual School Health & Immunization Survey
- **URL**: https://www.nvha.nv.gov/working-together/office-of-analytics/children-and-families/
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Nevada School Immunization Survey across Kindergarten, 7th Grade, and 12th Grade by county (`rk = d92f1b0e-f3ae-4a46-ab2b-01db6a5098c5`), distinct from population-level NV WebIZ registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_nv', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_nv', project_dir = 'schoolvax')
```
