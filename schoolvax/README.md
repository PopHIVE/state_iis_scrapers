# schoolvax — State School & Childcare Immunization Survey Scrapers

> **FLAGGED & SEPARATED FROM STATE IIS (`data/`)**
> All 33 `dcf` source projects in this directory collect data from **Annual State School, Kindergarten, Grade-Entry, or Childcare Immunization Compliance & Exemption Surveys** (including states where schools self-report annual compliance rosters through a school-nurse module inside an IIS portal), **not** population-level Immunization Information System (IIS) registry surveillance.

## Overview

- **Total Projects**: **33 jurisdictions** (`schoolvax_<st>`, `34` standardized files, `13,913` rows, **0 `dcf_check` issues**)
  - **30 Dual-Covered States** (states that have *both* a School Immunization Survey project here in `schoolvax/` *and* a separate verified State IIS registry project in `data/iis_<st>`): `AL`, `AZ`, `CA`, `CO`, `CT`, `DE`, `FL`, `HI`, `ID`, `IN`, `KS`, `MA`, `MD`, `ME`, `MI`, `NC`, `ND`, `NH`, `NJ`, `NM`, `NV`, `OH`, `OK`, `OR`, `PA`, `RI`, `SC`, `SD`, `UT`, `VT`
  - **3 School-Survey-Only States** (states whose public immunization reporting consists solely of annual school compliance/exemption surveys, with no public State IIS dataset): `MO`, `MS`, `NE`
- **Column Prefix Convention**: All survey value columns use the `schoolvax_` prefix (`schoolvax_{agegroup}_{vaccine}_{suffix}`) to prevent confusion with `iis_*` registry measures in `data/`.
- **Metadata Flagging**: Every project carries `"source_classification": "school_immunization_survey"` in both `process.json` and `measure_info.json` (`_sources`).

## Checking & Processing (`dcf`)

Because `schoolvax/` includes its own `settings.json` (`"data_dir": "."`), the root `dcf::dcf_build()` / `dcf::dcf_check()` commands operate strictly on pure State IIS sources in `data/`, while all 33 school survey projects can be validated and run directly via `project_dir = "schoolvax"`:

```r
# Validate all 33 school immunization survey projects
dcf::dcf_check(project_dir = "schoolvax")

# Process / rebuild all 33 school immunization survey projects
dcf::dcf_process(project_dir = "schoolvax")

# Check or process a single state
dcf::dcf_check("schoolvax_ca", project_dir = "schoolvax")
dcf::dcf_process("schoolvax_ca", project_dir = "schoolvax")
```
