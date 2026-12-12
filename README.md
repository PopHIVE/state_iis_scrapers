# state_iis_scrapers

This is a Data Collection Framework (`dcf`) repository separating verified **State Immunization Information System (IIS)** surveillance pipelines from **Annual State School & Childcare Immunization Survey** pipelines:

- **`data/` (`iis_<st>`)** — **48 verified State IIS `dcf` source projects** (`46` states + District of Columbia + New York City; `80` standardized files, `166,724` rows, **0 `dcf::dcf_check()` issues**). Contains **only** datasets confirmed to originate from state/city immunization registries (`iis_*` column prefix). IIS MMR coverage is available for **32** jurisdictions (see [`VACCINE_AGE_COVERAGE_SUMMARY.md`](VACCINE_AGE_COVERAGE_SUMMARY.md)). Only 4 states (`AR`, `MO`, `MS`, `NE`) publish zero machine-readable public State IIS coverage/dose tables.
- **`schoolvax/` (`schoolvax_<st>`)** — **33 flagged School & Childcare Immunization Survey `dcf` source projects** (`34` standardized files, `13,913` rows, **0 `dcf::dcf_check(project_dir = "schoolvax")` issues**). Uses the `schoolvax_*` column prefix and `"source_classification": "school_immunization_survey"` metadata flag.

## Checking & Processing State IIS Sources (`data/`)

```r
# Validate all 48 State IIS projects
dcf::dcf_check()

# Process / rebuild State IIS projects
dcf::dcf_process()
```

## Checking & Processing School Immunization Survey Sources (`schoolvax/`)

```r
# Validate all 33 School Immunization Survey projects
dcf::dcf_check(project_dir = "schoolvax")

# Process / rebuild School Immunization Survey projects
dcf::dcf_process(project_dir = "schoolvax")
```

See [`IIS_Dashboard_Reconnaissance.md`](IIS_Dashboard_Reconnaissance.md) and [`schoolvax/README.md`](schoolvax/README.md) for the complete 52-jurisdiction provenance audit and architecture details.
