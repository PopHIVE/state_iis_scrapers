# iis_al (Alabama — ImmPRINT COVID-19 Vaccinations, Archived Official ADPH FeatureServer)

- **Verified State IIS Source**: Alabama Department of Public Health (ADPH) — Immunization Patient Resources with Integrated Technology (**ImmPRINT**)
- **Endpoint**: `https://services7.arcgis.com/4RQmZZ0yaZkGR1zy/arcgis/rest/services/Vaccination_Dashboard_AGOL_v4_PUBLIC_VIEW/FeatureServer`
- **Coverage & Status**: Official archived ADPH ImmPRINT public FeatureServer (Table 8 `Data Status` confirms `"Latest ImmPRINT data | 05/18/2023"`). Includes monthly COVID-19 vaccine doses administered to Alabama residents across all 67 counties (`01001`–`01133`) and statewide (`01`) from `2020-12` through `2023-05`, plus cumulative 1+ dose, completed primary series, booster, and age-stratified (`00-04` through `75+`) counts and coverage rates as of `2023-05-18`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_al', project_dir = '.')
dcf::dcf_process('iis_al', project_dir = '.')
```
