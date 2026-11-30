# schoolvax_co (Colorado — School & Child Care Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_co` to `schoolvax/schoolvax_co`.

- **Verified Source**: Colorado Department of Public Health and Environment (CDPHE) — School and Child Care Immunization Data Reporting (SCCIDR)
- **URL**: https://cdphe.colorado.gov/school-and-child-care-immunization-data
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school- and facility-reported compliance and exemption survey (Child Care/Preschool, Kindergarten, and K-12 School) across Colorado's 64 counties, distinct from population-level CIIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_co', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_co', project_dir = 'schoolvax')
```
