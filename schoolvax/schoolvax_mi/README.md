# schoolvax_mi (Michigan — School & Childcare Immunization Survey)

> **FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)**
> Moved from `data/iis_mi` to `schoolvax/schoolvax_mi`.

- **Verified Source**: Michigan Department of Health and Human Services (MDHHS) — Annual IP-100/IP-101 School & Childcare Immunization and Waiver Reporting
- **URL**: https://www.michigan.gov/mdhhs/adult-child-serv/childrenfamilies/immunizations/data-statistics/countyimmsreportcards
- **Provenance Note**: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Michigan IP-100 (Schools) and IP-101 (Childcare) compliance and waiver assessment submitted via MCIR/SIRS (`ChildCare` & `Schools` sheets of `mi_report_card_all_data.xlsx`), distinct from population-level MCIR IIS cohort surveillance.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('schoolvax_mi', project_dir = 'schoolvax')
dcf::dcf_process('schoolvax_mi', project_dir = 'schoolvax')
```
