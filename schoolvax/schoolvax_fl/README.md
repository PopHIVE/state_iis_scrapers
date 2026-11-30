# schoolvax_fl (Florida — Kindergarten Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_fl` to `schoolvax/schoolvax_fl`.

- **Verified Source**: Florida Department of Health (FL DOH) — Annual Kindergarten Immunization Survey (`FLHealthCHARTS cid=75`)
- **URL**: https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=NonVitalIndNoGrp.TenYrsRpt&cid=75
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Kindergarten Immunization Survey covering enrolled public and private kindergarten students across all 67 Florida counties, distinct from population-level Florida SHOTS IIS surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_fl', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_fl', project_dir = 'schoolvax')
```
