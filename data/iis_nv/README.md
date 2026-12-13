# iis_nv (Nevada — NV WebIZ Childhood & Respiratory Immunizations)

- **Verified State IIS Source**: Nevada Health Authority (NVHA) and Nevada Division of Public and Behavioral Health (DPBH), Nevada WebIZ (the state immunization information system).
- **Routine** (`standard/data_routine.csv.gz`): 7-vaccine series coverage (19–35 months) by county and statewide, from the NVHA Health Profiles dashboard (Power BI).
- **Childhood by 24 months** (`standard/data_childhood_24mo.csv.gz`)
  - **Source**: Table 18 (page 116) of the NSIP *Vaccine Landscape Report 2023*, https://dpbh.nv.gov/uploadedFiles/dpbhnvgov/content/Programs/Immunization/COVID/NSIP%20Vaccine%20Landscape%20Report_Final_2023.pdf
  - **Coverage**: statewide coverage by age 24 months for analysis years 2019–2021 (birth years 2016–2019), for DTaP (3+ & 4+), polio, MMR, Hib (primary & full), varicella, PCV (3+ & 4+), hepatitis A and the 7-series.
  - **Transcription**: the table is an image in the PDF, so it is hand-transcribed in `raw/nv_landscape_2023_table18.csv.gz`.
  - **Caveat**: 2021 denominators were State Demographer projections at publication.
- **Respiratory** (`standard/data_respiratory.csv.gz`): influenza, RSV and COVID-19 from the NVHA respiratory surveillance dashboards.
- **Note**: school survey data are in `schoolvax/schoolvax_nv`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_nv', project_dir = '.')
dcf::dcf_process('iis_nv', project_dir = '.')
```
