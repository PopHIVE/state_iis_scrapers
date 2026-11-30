# iis_ut (Utah — USIIS Early Childhood, Teen, Adult & Influenza Immunizations)

- **Verified State IIS Source**: Utah Department of Health and Human Services (Utah DHHS) — Utah Statewide Immunization Information System (USIIS) (*Utah's Immunization Dashboard*)
- **URL**: https://avrpublic.dhhs.utah.gov/imms_dashboard/
- **Provenance & Geography Notes**:
  - Strictly extracts **USIIS registry** tables only (`usiischildhoodtable`, `USIISTeenHPVTable`, `USIISTeenOtherTable`, `USIISTeenMeningTable`, `AdultTable`, `usiischildflutable`, and `usiisadultflutable`). CDC NIS, BRFSS survey estimates, and school immunization exemption survey outputs (`schoolvax/schoolvax_ut`) are excluded.
  - Raw USIIS extracts (`raw/ut_usiis_routine.csv.gz`, `raw/ut_usiis_respiratory.csv.gz`) retain all 13 Local Health Districts (LHDs) plus statewide Utah; standardized outputs (`standard/data_routine.csv.gz`, `standard/data_respiratory.csv.gz`) map Statewide (`49`) and Utah's 7 single-county LHDs (`49011`, `49035`, `49037`, `49043`, `49045`, `49049`, `49051`) to exact FIPS codes while excluding multi-county LHDs.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_ut', project_dir = '.')
dcf::dcf_process('iis_ut', project_dir = '.')
```
