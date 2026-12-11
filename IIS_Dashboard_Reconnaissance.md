# State IIS Dashboard Reconnaissance & Provenance Separation
## PopHIVE Project — Complete 50-State + DC + NYC Sweep (`data/` vs. `schoolvax/`)

This document summarizes the nationwide reconnaissance, source-by-source provenance verification, clean separation between **State Immunization Information System (IIS)** registry surveillance (`data/iis_*`) and **Annual School / Childcare Immunization Surveys** (`schoolvax/schoolvax_*`), and second-sweep IIS recovery across **all 50 US states, the District of Columbia, and New York City (52 jurisdictions)**.

### Executive Summary

- **Verified State IIS Scrapers (`data/iis_*`)**: **48 `dcf` data source projects** (`46` states + District of Columbia + New York City), producing **72 compressed `standard/*.csv.gz` datasets** (**165,713 rows**) with **0 `dcf::dcf_check()` issues**. Every output file in `data/` has been audited against raw payloads and official state health department methodology notes to confirm it originates from the jurisdiction's IIS registry (excluding school compliance surveys, CDC NIS, and BRFSS).
- **Flagged & Separated School Survey Scrapers (`schoolvax/schoolvax_*`)**: **33 `dcf` data source projects**, producing **34 compressed `standard/*.csv.gz` datasets** (**13,913 rows**) with **0 `dcf::dcf_check(project_dir = "schoolvax")` issues**:
  - **12 Pure School-Survey Pipelines Moved Out of `data/`**: `AL`, `CA`, `HI`, `ID`, `IN`, `KS`, `MO`, `MS`, `NE`, `NH`, `NJ`, `UT`.
  - **21 Hybrid State Pipelines Split Cleanly**: `AZ`, `CO`, `CT`, `DE`, `FL`, `MA`, `MD`, `ME`, `MI`, `NC`, `ND`, `NM`, `NV`, `OH`, `OK`, `OR`, `PA`, `RI`, `SC`, `SD`, `VT`.
- **Second Sweep Recovery (`10` Newly Added Verified State IIS Pipelines)**:
  - **5 Active (2025–2026) State IIS Sources Added**:
    - **California (`data/iis_ca` — CAIR2)**: Active CDPH `vaccine-progress-dashboard` county COVID-19 series (`2020-12`–`2026-11`), weekly pure-CAIR2 statewide Flu & COVID doses by age (`rv-dashboard.csv`, excluding NIS-rescaled strings), and bi-weekly county Mpox `JYNNEOS` vaccinations (`4,934` rows).
    - **Indiana (`data/iis_in` — CHIRP)**: All 4 live quarterly IDOH CHIRP dashboards on `datavizpublic.in.gov` (`19–35m`, `9–12y` HPV, `13–18y` Adolescent, `19+` Adult through `2026 Q3`), MPH CKAN `cra_mph_data.xlsx` (`2012 Q1`–`2024 Q4` across all 92 counties), pediatric Flu `Map.csv`, and CHIRP county COVID-19 (`18,690` rows).
    - **Kansas (`data/iis_ks` — KSWebIZ)**: Active KDHE 8-season Influenza dashboard (`Fludb-StateView1`, `2019–2020` through `2026–2027`) and monthly COVID-19 dashboard (`COVID-19VaccineDashboard` through `2026–2027 Updated`) across all 105 counties + state (`1,956` rows).
    - **Utah (`data/iis_ut` — USIIS)**: Headless `chromote` extraction of the 7 dedicated **USIIS** `DT::datatable` endpoints on `avrpublic.dhhs.utah.gov/imms_dashboard/` (Early Childhood, Teen, Adult, and Seasonal Influenza, `2019`–`2025`, strictly excluding NIS, BRFSS, and REDcap school tabs; `493` rows).
    - **New Jersey (`data/iis_nj` — NJIIS)**: Active monthly NJDOH Mpox (`JYNNEOS` Dose 1 & Dose 2) NJIIS VizQL dashboard across all 21 counties + statewide (`2022-06`–`2026-11`, `74` rows; NJDOH publishes no routine or COVID/Flu/RSV NJIIS data publicly).
  - **5 Official Archived State IIS Sources Added**:
    - **Montana (`data/iis_mt` — imMTrax)**: Official MT DPHHS `2020CountyCoverageBy24months.pdf` & `2020CountyCoverageBy13years.pdf` county routine `imMTrax` tables (excluding CDC NIS benchmark rows) + `Montana_COVID19_Vaccination_Data_Public_View` FeatureServer across all 56 counties + state (`193` rows).
    - **Alabama (`data/iis_al` — ImmPRINT)**: Official ADPH `Vaccination_Dashboard_AGOL_v4_PUBLIC_VIEW` FeatureServer (`"Latest ImmPRINT data | 05/18/2023"` across all 67 counties + 8 age cohorts, `2,652` rows).
    - **Hawaii (`data/iis_hi` — HIR / HiSIS)**: Official HDOH `HawaiiCOVID-19VaccinationSummary` (`2020-11`–`2025-06` across all 4 counties + state + 9 age bands, `251` rows).
    - **Idaho (`data/iis_id` — IRIS)**: Official IDHW `COVID-19VaccineDataDashboard` (`VaccineUptakeIdahoIIS` across all 44 counties + statewide daily doses & 16 age cohorts through `2025-05-15`, `1,673` rows).
    - **New Hampshire (`data/iis_nh` — NHIIS)**: Official NH DHHS WISDOM `COVID19LegacyVaccine` Tableau Cloud archive via pure-R HS256 Connected App JWT (`2020-12`–`2023-05` across all 10 counties + state + 11 age bands, `3,630` rows).
- **Verified No Public State IIS Data (`4` States Only)**: Exhaustive probing confirmed that only **4 US states** publish zero machine-readable public State IIS datasets: **Arkansas (`AR` — WebIZ)**, **Mississippi (`MS` — MIIX)**, **Missouri (`MO` — ShowMeVax)**, and **Nebraska (`NE` — NESIIS)** (note: `MO`, `MS`, and `NE` do publish annual School Immunization Survey datasets in `schoolvax/`).

---

## Column Naming & Metadata Flagging Conventions

### 1. Verified State IIS (`data/iis_<st>`)
```
iis_{agegroup}_{vaccine}_{suffix}
```
- Exclusively used for population/registry measures derived from a state or city Immunization Information System (`data/`).

### 2. Flagged School & Childcare Immunization Surveys (`schoolvax/schoolvax_<st>`)
```
schoolvax_{agegroup}_{vaccine}_{suffix}
```
- Exclusively used for annual school, kindergarten, grade-entry, or childcare compliance & exemption survey measures (`schoolvax/`).
- Every project in `schoolvax/` includes `"source_classification": "school_immunization_survey"` in both `process.json` and `measure_info.json` (`_sources`), plus a `# FLAGGED: SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS)` banner in `ingest.R` and `README.md`.

---

## Verified Unavailable State IIS Jurisdictions (4 States)

| State | Registry | School Survey Available? | Findings & Reason State IIS Unavailable |
|---|---|---|---|
| **Arkansas (`AR`)** | WebIZ | No *(Act 676 per-school only)* | WebIZ (`adhimmreglive.arkansas.gov`) is strictly provider-authenticated. Active ADH Flu & COVID hubs report cases/ED/deaths only; ADH SHIP Flu/HPV tables are CDC BRFSS and NIS-Teen phone surveys; `data.arkansas.gov` is decommissioned. |
| **Mississippi (`MS`)** | MIIX | Yes (`schoolvax/schoolvax_ms`) | MIIX (`miixhealthyms.org`) is provider-only. MSDH Annual Report 24m coverage cites CDC NIS-Child; weekly flu PDFs track ILI/cases only; legacy COVID vaccine pages redirect to CDC. |
| **Missouri (`MO`)** | ShowMeVax | Yes (`schoolvax/schoolvax_mo`) | ShowMeVax (`showmevax.health.mo.gov`) is provider-only. MO DHSS `InfluenzaDashboard` reports ILI/cases/deaths only; MOPHIMS/MICA & MoHealthData host vital stats and CLS/BRFSS/YRBS surveys; `data.mo.gov` has shipments/clinics only; pandemic vaccine dashboard is retired (`404`). |
| **Nebraska (`NE`)** | NESIIS | Yes (`schoolvax/schoolvax_ne`) | NESIIS provides individual client lookup only. Audited `/conceptualschema` across all 4 NE DHHS Respiratory Power BI US Gov models (Flu, COVID-19, RSV, Other) — zero vaccination entities; legacy NESIIS COVID-19 ArcGIS Experience (`ece0db09da4d4ca68252c3967aa1e9dd`) returns `HTTP 403`. |

---

## Complete 52-Jurisdiction Status (`48` State IIS in `data/` + `33` School Surveys in `schoolvax/`)

| Jurisdiction | Verified State IIS Project (`data/`) | IIS Rows | IIS Output Files | Separated School Survey Project (`schoolvax/`) | School Rows | School Output Files |
|---|---|---:|---|---|---:|---|
| Alabama | `data/iis_al` (ImmPRINT archive) | 2,652 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_al` (ADPH School Entry Survey) | 338 | `data.csv.gz` |
| Alaska | `data/iis_ak` (VacTrAK) | 179 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | — | — | — |
| Arizona | `data/iis_az` (ASIIS) | 96 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_az` (AZDHS IDR Survey) | 191 | `data.csv.gz` |
| Arkansas | — *(WebIZ provider-only)* | — | — | — *(Act 676 per-school only)* | — | — |
| California | `data/iis_ca` (CAIR2 active) | 4,934 | `data_covid_county.csv.gz`, `data_mpox.csv.gz`, `data_respiratory_weekly.csv.gz` | `schoolvax/schoolvax_ca` (CDPH Kindergarten Assessment) | 322 | `data.csv.gz` |
| Colorado | `data/iis_co` (CIIS) | 4,491 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_co` (CDPHE SCCIDR) | 1,716 | `data.csv.gz` |
| Connecticut | `data/iis_ct` (CT WiZ) | 464 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_ct` (CT DPH School Survey) | 354 | `data.csv.gz` |
| Delaware | `data/iis_de` (DelVAX) | 3,196 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_de` (DE Kindergarten Survey PDF) | 7 | `data.csv.gz` |
| District of Columbia | `data/iis_dc` (DOCIIS) | 8 | `data.csv.gz` | — | — | — |
| Florida | `data/iis_fl` (Florida SHOTS + flagged 2yr sample) | 772 | `data_routine.csv.gz` | `schoolvax/schoolvax_fl` (FL Kindergarten Survey) | 670 | `data.csv.gz` |
| Georgia | `data/iis_ga` (GRITS) | 2,080 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | — | — | — |
| Hawaii | `data/iis_hi` (HIR archive) | 251 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_hi` (HDOH Form EPI 12B) | 14 | `data.csv.gz` |
| Idaho | `data/iis_id` (IRIS archive) | 1,673 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_id` (IDHW School Report SIR) | 405 | `data.csv.gz` |
| Illinois | `data/iis_il` (I-CARE) | 100 | `data.csv.gz` | — | — | — |
| Indiana | `data/iis_in` (CHIRP active) | 18,690 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_in` (IDOH School Assessment) | 900 | `data.csv.gz` |
| Iowa | `data/iis_ia` (IRIS) | 304 | `data.csv.gz` | — | — | — |
| Kansas | `data/iis_ks` (KSWebIZ active) | 1,956 | `data_covid.csv.gz`, `data_flu.csv.gz` | `schoolvax/schoolvax_ks` (KDHE Kindergarten Survey) | 109 | `data.csv.gz` |
| Kentucky | `data/iis_ky` (KYIR) | 2,406 | `data.csv.gz` | — | — | — |
| Louisiana | `data/iis_la` (LINKS) | 385 | `data.csv.gz` | — | — | — |
| Maine | `data/iis_me` (ImmPact) | 68 | `data_routine.csv.gz` | `schoolvax/schoolvax_me` (MeCDC School Assessment) | 51 | `data.csv.gz` |
| Maryland | `data/iis_md` (ImmuNet) | 736 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_md` (MDH Kindergarten Survey) | 25 | `data.csv.gz` |
| Massachusetts | `data/iis_ma` (MIIS) | 15 | `data.csv.gz` | `schoolvax/schoolvax_ma` (MDPH Pre-K/K/G7 Surveys) | 15 | `data.csv.gz` |
| Michigan | `data/iis_mi` (MCIR) | 1,798 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_mi` (MI IP-100/IP-101 Waivers) | 334 | `data.csv.gz` |
| Minnesota | `data/iis_mn` (MIIC) | 837 | `data.csv.gz`, `data_race_ethnicity.csv.gz` | — | — | — |
| Mississippi | — *(MIIX provider-only)* | — | — | `schoolvax/schoolvax_ms` (MSDH Forms 121/122) | 337 | `data.csv.gz` |
| Missouri | — *(ShowMeVax provider-only)* | — | — | `schoolvax/schoolvax_mo` (MO DHSS Form CD-31) | 579 | `data.csv.gz` |
| Montana | `data/iis_mt` (imMTrax routine + COVID) | 193 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | — | — | — |
| Nebraska | — *(NESIIS client-lookup only)* | — | — | `schoolvax/schoolvax_ne` (NE DHHS SIS) | 2,098 | `data.csv.gz` |
| Nevada | `data/iis_nv` (NV WebIZ) | 198 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_nv` (NV School Survey) | 216 | `data.csv.gz` |
| New Hampshire | `data/iis_nh` (NHIIS archive) | 3,630 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_nh` (NH Granite Trace Surveys) | 44 | `data.csv.gz` |
| New Jersey | `data/iis_nj` (NJIIS Mpox active) | 74 | `data.csv.gz` | `schoolvax/schoolvax_nj` (NJDOH ASR / IMM-7) | 528 | `data.csv.gz` |
| New Mexico | `data/iis_nm` (NMSIIS) | 680 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_nm` (NMDOH Student Exemptions) | 442 | `data.csv.gz` |
| New York City | `data/iis_nyc` (NYC CIR) | 570 | `data.csv.gz`, `data_flu.csv.gz`, `data_race.csv.gz` | — | — | — |
| New York State | `data/iis_ny` (NYSIIS) | 2,542 | `data.csv.gz` | — | — | — |
| North Carolina | `data/iis_nc` (NCIR) | 2,626 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_nc` (NCDHHS Kindergarten Survey) | 101 | `data.csv.gz` |
| North Dakota | `data/iis_nd` (NDIIS) | 4,584 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_nd` (ND School Survey) | 1,755 | `data.csv.gz` |
| Ohio | `data/iis_oh` (ImpactSIIS) | 89 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_oh` (ODH Kindergarten Assessment) | 9 | `data.csv.gz` |
| Oklahoma | `data/iis_ok` (OSIIS) | 149 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_ok` (OSDH Kindergarten Survey) | 156 | `data.csv.gz` |
| Oregon | `data/iis_or` (ALERT IIS) | 559 | `data_adolescent.csv.gz`, `data_ec.csv.gz` | `schoolvax/schoolvax_or` (OHA K-12 & Preschool Reports) | 70 | `data_k12.csv.gz`, `data_preschool.csv.gz` |
| Pennsylvania | `data/iis_pa` (PA-SIIS) | 68 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_pa` (PA DOH SILR School Survey) | 610 | `data.csv.gz` |
| Rhode Island | `data/iis_ri` (RICAIR) | 18 | `data_routine.csv.gz` | `schoolvax/schoolvax_ri` (RIDOH School & Childcare Surveys) | 221 | `data.csv.gz` |
| South Carolina | `data/iis_sc` (SIMON) | 4 | `data_respiratory.csv.gz` | `schoolvax/schoolvax_sc` (SC 45-Day School Report) | 42 | `data.csv.gz` |
| South Dakota | `data/iis_sd` (SDIIS; NIS-Child removed) | 534 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_sd` (SD School Audit) | 792 | `data.csv.gz` |
| Tennessee | `data/iis_tn` (TennIIS) | 7,125 | `data.csv.gz` | — | — | — |
| Texas | `data/iis_tx` (ImmTrac2) | 78,019 | `data.csv.gz` | — | — | — |
| Utah | `data/iis_ut` (USIIS active) | 493 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_ut` (UT DHHS/USBE K & G7 Reports) | 192 | `data.csv.gz` |
| Vermont | `data/iis_vt` (VT IMR) | 588 | `data_respiratory.csv.gz`, `data_routine.csv.gz` | `schoolvax/schoolvax_vt` (VDH School & Childcare Survey) | 270 | `data.csv.gz` |
| Virginia | `data/iis_va` (VIIS) | 6,477 | `data.csv.gz`, `data_race_ethnicity.csv.gz` | — | — | — |
| Washington | `data/iis_wa` (WAIIS) | 1,512 | `data.csv.gz`, `data_race.csv.gz` | — | — | — |
| West Virginia | `data/iis_wv` (WVSIIS) | 392 | `data.csv.gz` | — | — | — |
| Wisconsin | `data/iis_wi` (WIR adult + child/adolescent) | 6,265 | `data.csv.gz`, `data_child_adolescent.csv.gz`, `data_child_adolescent_demographic.csv.gz` | — | — | — |
| Wyoming | `data/iis_wy` (WyIR) | 233 | `data.csv.gz` | — | — | — |
