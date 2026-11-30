# schoolvax_az (Arizona — School & Childcare Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_az` to `schoolvax/schoolvax_az`.

- **Verified Source**: Arizona Department of Health Services (AZDHS) — Annual Immunization Data Reports (IDR)
- **URL**: https://www.azdhs.gov/preparedness/epidemiology-disease-control/immunization/index.php#reports-immunization-coverage
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school- and facility-reported Immunization Data Reports (IDR) covering enrolled Child Care, Kindergarten, and 6th Grade students across Arizona's 15 counties, distinct from population-level ASIIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_az', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_az', project_dir = 'schoolvax')
```
