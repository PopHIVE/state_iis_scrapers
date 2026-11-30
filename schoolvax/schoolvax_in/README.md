# schoolvax_in (Indiana — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_in` to `schoolvax/schoolvax_in`.

- **Verified Source**: Indiana Department of Health (IDOH) — Annual School Immunization Assessment (School Supplemental Dashboard)
- **URL**: https://hub.mph.in.gov/dataset/immunization-division-s-school-supplemental-dashboard
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school compliance rosters for grades K, 1, 6, 7, and 12 submitted by school nurses via the CHIRP School Nurse Module (SNM) against DOE enrollment under IC 20-34-4-6, distinct from population-level CHIRP IIS surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_in', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_in', project_dir = 'schoolvax')
```
