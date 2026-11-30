# schoolvax_id (Idaho — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_id` to `schoolvax/schoolvax_id`.

- **Verified Source**: Idaho Department of Health & Welfare (IDHW) — Annual Idaho School Immunization Report (SIR)
- **URL**: https://public.tableau.com/views/IdahoSchoolImmunizationReport/Storyfinal
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual fall school compliance and exemption report for grades K, 1, 7, and 12 submitted by schools via the IRIS school reporting module, distinct from population-level IRIS IIS surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_id', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_id', project_dir = 'schoolvax')
```
