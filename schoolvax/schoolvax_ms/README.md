# schoolvax_ms (Mississippi — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_ms` to `schoolvax/schoolvax_ms`.

- **Verified Source**: Mississippi State Department of Health (MSDH) — Annual School Immunization Compliance (Form 121) & Exemptions (Form 122) Reports
- **URL**: https://msdh.ms.gov/programs-services/public-health-services/immunizations/school-immunizations
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Kindergarten/K-12 school Certificate of Immunization Compliance (Form 121) and Exemption (Form 122) reports, distinct from population-level MIIX IIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ms', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ms', project_dir = 'schoolvax')
```
