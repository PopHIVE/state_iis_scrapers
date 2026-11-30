# schoolvax_oh (Ohio — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_oh` to `schoolvax/schoolvax_oh`.

- **Verified Source**: Ohio Department of Health (ODH) — Annual Kindergarten Immunization Assessment
- **URL**: https://analytics.das.ohio.gov/t/ODHDPPUB/views/BID-KindergartenImmunizationAssessment/0_LandingPage
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Ohio Department of Health Kindergarten Immunization Assessment measuring required vaccine completion and medical/non-medical exemptions, distinct from population-level ImpactSIIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_oh', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_oh', project_dir = 'schoolvax')
```
