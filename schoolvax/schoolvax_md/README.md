# schoolvax_md (Maryland — Kindergarten Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_md` to `schoolvax/schoolvax_md`.

- **Verified Source**: Maryland Department of Health (MDH) — Center for Immunization Annual Kindergarten Vaccine Coverage Survey
- **URL**: https://health.maryland.gov/phpa/OIDEOR/IMMUN/Pages/back-to-school-immunization-requirements.aspx
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Kindergarten Vaccine Coverage & Exemption Survey across Maryland's 24 county-equivalent jurisdictions and statewide, distinct from population-level ImmuNet IIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_md', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_md', project_dir = 'schoolvax')
```
