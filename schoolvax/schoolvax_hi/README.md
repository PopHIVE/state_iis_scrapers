# schoolvax_hi (Hawaii — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_hi` to `schoolvax/schoolvax_hi`.

- **Verified Source**: Hawaii Department of Health (HDOH) — Annual School Immunization & Examination Requirements Report (Form EPI 12B)
- **URL**: https://health.hawaii.gov/docd/resources/reports/school-health-requirements-reports/
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Form EPI 12B public and private school self-reported compliance and exemption summaries, distinct from the Hawaii Immunization Registry (HIR).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_hi', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_hi', project_dir = 'schoolvax')
```
