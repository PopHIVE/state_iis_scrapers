# schoolvax_or (Oregon — School & Child Care Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Split from `data/iis_or` to `schoolvax/schoolvax_or`.

- **Verified Source**: Oregon Health Authority (OHA) — Annual School and Child Care Immunization Reports
- **URL**: https://www.oregon.gov/oha/PH/PREVENTIONWELLNESS/VACCINESIMMUNIZATION/GETTINGIMMUNIZED/Pages/SchRateShare.aspx
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school- and facility-reported K-12 (`data_k12.csv.gz`) and Preschool/Child Care (`data_preschool.csv.gz`) immunization reports aggregated by county, distinct from population-level ALERT IIS registry data (`data/iis_or`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_or', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_or', project_dir = 'schoolvax')
```
