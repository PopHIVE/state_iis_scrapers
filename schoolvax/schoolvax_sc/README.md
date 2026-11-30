# schoolvax_sc (South Carolina — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Split from `data/iis_sc` to `schoolvax/schoolvax_sc`.

- **Verified Source**: South Carolina Department of Public Health (SC DPH) — 45-Day School Immunization Certification Report
- **URL**: https://dph.sc.gov/diseases-conditions/infectious-diseases/immunizations/immunization-coverage-and-exemption-rates
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported 45-Day Certificate of Immunization compliance report aggregated by county, distinct from population-level SIMON IIS registry data (`data/iis_sc`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_sc', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_sc', project_dir = 'schoolvax')
```
