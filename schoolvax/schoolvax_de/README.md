# schoolvax_de (Delaware — Kindergarten Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_de` to `schoolvax/schoolvax_de`.

- **Verified Source**: Delaware Division of Public Health (DPH) — Annual Kindergarten School Immunization Survey
- **URL**: https://dhss.delaware.gov/wp-content/uploads/sites/12/dph/pdf/School_Survey_Exemption_Rates.pdf
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Kindergarten Immunization Status Survey (statewide compliance, medical exemption, religious exemption, and out-of-compliance rates), distinct from population-level DelVAX IIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_de', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_de', project_dir = 'schoolvax')
```
