# schoolvax_ct (Connecticut — School Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_ct` to `schoolvax/schoolvax_ct`.

- **Verified Source**: Connecticut Department of Public Health (CT DPH) — Annual School Immunization & Exemption Survey (`8kid-pp5k` County/Planning Region & `rsry-2bcn` Statewide)
- **URL**: https://data.ct.gov/d/8kid-pp5k
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported immunization compliance and medical/religious exemption survey covering enrolled Pre-K, Kindergarten, and Grade 7 students across Connecticut counties/planning regions and statewide, distinct from population-level CT WiZ IIS registry surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_ct', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_ct', project_dir = 'schoolvax')
```
