# schoolvax_mo (Missouri — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_mo` to `schoolvax/schoolvax_mo`.

- **Verified Source**: Missouri Department of Health & Senior Services (DHSS) — Annual School Immunization Survey (Form CD-31)
- **URL**: https://health.mo.gov/schools-childcare/school-immunizations-dashboard
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Form CD-31 school compliance and medical/religious exemption survey submitted by school administrators under Section 167.181 RSMo, distinct from ShowMeVax IIS registry data.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_mo', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_mo', project_dir = 'schoolvax')
```
