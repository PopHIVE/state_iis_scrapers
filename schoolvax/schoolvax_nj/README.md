# schoolvax_nj (New Jersey — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_nj` to `schoolvax/schoolvax_nj`.

- **Verified Source**: New Jersey Department of Health (NJDOH) — Annual Immunization Status Report (ASR / Form IMM-7)
- **URL**: https://www.nj.gov/health/cd/statistics/imm-status-reports/dashboard.shtml
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Mandatory annual Pre-K/Childcare, Kindergarten, and Grade 6 school/facility immunization compliance and exemption survey under N.J.A.C. 8:57-4, distinct from population-level NJIIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_nj', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_nj', project_dir = 'schoolvax')
```
