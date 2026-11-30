# schoolvax_ri (Rhode Island — School & Childcare Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Split from `data/iis_ri` to `schoolvax/schoolvax_ri`.

- **Verified Source**: Rhode Island Department of Health (RIDOH) — Annual School Immunization Survey & Childcare Provider Immunization Survey
- **URL**: https://ricair-data-rihealth.hub.arcgis.com/pages/home
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual RIDOH School Immunization Survey and Childcare Provider Immunization Survey aggregated from municipality to county and statewide levels, distinct from population-level RICAIR registry surveillance (`data/iis_ri`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ri', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ri', project_dir = 'schoolvax')
```
