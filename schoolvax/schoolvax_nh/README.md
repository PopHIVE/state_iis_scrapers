# schoolvax_nh (New Hampshire — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_nh` to `schoolvax/schoolvax_nh`.

- **Verified Source**: New Hampshire Department of Health and Human Services (DHHS) — Annual School & Childcare Immunization Reports
- **URL**: https://www.dhhs.nh.gov/programs-services/disease-prevention/nh-immunization-program
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual online self-reported compliance and exemption surveys submitted by NH schools and licensed childcare centers via Granite Trace under RSA 141-C, distinct from NHIIS registry data.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_nh', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_nh', project_dir = 'schoolvax')
```
