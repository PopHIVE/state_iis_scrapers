# schoolvax_ut (Utah — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_ut` to `schoolvax/schoolvax_ut`.

- **Verified Source**: Utah Department of Health and Human Services (DHHS) / USBE — Annual Kindergarten & 7th Grade School Immunization Reports
- **URL**: https://immunize.utah.gov/data-reports/
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual public, private, and parochial school immunization assessment collected jointly by Utah DHHS and USBE under Utah Code 53G-9-305(2)(b), distinct from USIIS registry data.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ut', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ut', project_dir = 'schoolvax')
```
