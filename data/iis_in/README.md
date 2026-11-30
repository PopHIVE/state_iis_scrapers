# iis_in (Indiana — CHIRP Routine & Respiratory Immunizations)

- **Verified State IIS Source**: Indiana Department of Health (IDOH) — Children and Hoosier Immunization Registry Program (`CHIRP`) via IDOH Public Health Data Navigator (`datavizpublic.in.gov`) and Indiana Management Performance Hub (`hub.mph.in.gov`).
- **Routine Coverage (`standard/data_routine.csv.gz`)**:
  - Childhood `19-35 Months` (`2012 Q1`–`2026 Q3+`, all 92 counties + population-weighted statewide `"18"`): Combined `4:3:1:3:3:1:4` series, DTaP, Polio, MMR, Hib, HepB, Varicella, PCV counts and rates.
  - Preteen `9-12 Years` (`2023 Q1`–`2026 Q3+`, all 92 counties + `"18"`): HPV initiation (`1+ dose`) and completion (`Up-to-Date`).
  - Adolescent `13-18 Years` (`2023 Q1`–`2026 Q3+`, all 92 counties + `"18"`): Tdap, Meningococcal (`MCV4`), HPV, MMR, HepB, Varicella.
  - Adult `19-26 Years`, `27-49 Years`, `50-64 Years`, `65+ Years` (`2023 Q2`–`2026 Q3+`, all 92 counties + `"18"`): Tdap, HPV, HepA, HepB, Shingles/Zoster, Pneumococcal.
- **Respiratory Coverage (`standard/data_respiratory.csv.gz`)**:
  - Pediatric Influenza (`6 Months - 8 Years`, `12-24 Months`, `9-18 Years`, all 92 counties) and Adult Quarterly Influenza (`19-26`, `27-49`, `50-64`, `65+`, all 92 counties + `"18"`).
  - CHIRP COVID-19 monthly cumulative snapshots (`2020-12`–`2023-05`, all 92 counties + `"18"`).

## Validation & Processing (`dcf`)
```r
dcf::dcf_check("iis_in", project_dir = ".")
dcf::dcf_process("iis_in", project_dir = ".")
```
