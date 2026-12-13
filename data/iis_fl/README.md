# iis_fl (Florida — Florida SHOTS / FLHealthCHARTS Immunizations)

## Data Sources & Methodology Flags

1. **`fl_shots_hpv` — Full-Population Florida SHOTS Adolescent HPV Initiation (`cid=0899`)**
   - **Coverage**: Ages 9–17 years across all **67 Florida counties + statewide** (`iis_hpv_count`, `iis_pop`, `iis_hpv_rate`).
   - **URL**: https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=HPV.TenYrsRpt&cid=0899
   - **Methodology**: Full-population State IIS surveillance from **Florida SHOTS**.

2. **`fl_shots_2yr_sample_survey` — 2-Year-Old Basic Series Stratified Birth-Cohort Sample Evaluated via Florida SHOTS (`cid=81`)**
   > **METHODOLOGY FLAG (`sampling_methodology_flag: "stratified_random_sample_evaluated_via_florida_shots"`)**:
   > Unlike `cid=0899` (full-population Florida SHOTS coverage across all 67 counties), FL DOH `cid=81` (`iis_7series_rate`, age `24 Months`) evaluates a **stratified random birth-cohort sample** across **Florida's 24 largest counties + statewide** using **Florida SHOTS** immunization registry records. Smaller counties are not individually sampled in `cid=81`.
   - **URL**: https://www.flhealthcharts.gov/ChartsReports/rdPage.aspx?rdReport=NonVitalIndRateOnly.TenYrsRpt&cid=81

3. **`fl_2yo_survey_report_2020` — 2-Year-Old Survey Report 2020, Table 3 (same sample survey, statewide by vaccine dose)**
   > **METHODOLOGY FLAG**: same stratified random sample evaluated via Florida SHOTS as `cid=81`.
   - **Coverage**: statewide coverage by age 24 months for DTaP, IPV, MMR, Hib, hepatitis B, varicella and PCV (PCV from 2010), plus the number of survey participants. Survey years 2001–2020, excluding 2009, which has no per-vaccine values. Output: `standard/data_childhood_survey.csv.gz`.
   - **Source**: an archived copy of the report is committed as `raw/fl_2yo_survey_2020.pdf`, because the FL DOH link no longer resolves: https://web.archive.org/web/20220319202321/https://www.floridahealth.gov/programs-and-services/immunization/resources/surveys/_documents/2yo2020.pdf. FL DOH has posted no later edition.

- **Note on School Survey Separation**: FL DOH's Annual Kindergarten Immunization Survey (`cid=75`) was separated into `schoolvax/schoolvax_fl`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_fl', project_dir = '.')
dcf::dcf_process('iis_fl', project_dir = '.')
```
