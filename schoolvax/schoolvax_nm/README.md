# schoolvax_nm (New Mexico — Student Vaccine Exemption Reports)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_nm` to `schoolvax/schoolvax_nm`.

- **Verified Source**: New Mexico Department of Health (NMDOH) — Annual Student Vaccine Exemption Certificates Reports
- **URL**: https://www.nmhealth.org/about/phd/idb/imp/data/
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual New Mexico Department of Health administrative reports of approved school/childcare student vaccine exemption certificates (ages <=18) by county (`enrollment` represents NM IBIS county child population age <=18 used by NMDOH as the student exemption denominator), distinct from population-level NMSIIS vaccination registry coverage.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_nm', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_nm', project_dir = 'schoolvax')
```
