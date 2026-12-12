# iis_ct (Connecticut — CT WiZ Childhood & Respiratory Immunizations)

- **Verified State IIS Source**: Connecticut Department of Public Health (CT DPH) — CT WiZ Immunization Information System (Socrata `uwzw-z5cm` & Respiratory Viral Disease Surveillance Dashboard)
- **URL**: https://data.ct.gov/d/uwzw-z5cm
- **Childhood** (`standard/data_childhood.csv.gz`)
  - **Source**: CT DPH *Early Childhood Vaccination Report* (Power BI), linked from https://portal.ct.gov/immunization
  - **Coverage**: statewide number and percentage of children vaccinated by 2 years old, for the 7-vaccine series and each vaccine (DTaP, polio, MMR, Hib, hepatitis B, varicella, PCV), plus the census-based denominator. Reported by the year the child turned 2 (2023–2025).
  - **Revisions**: in August 2026 CT DPH began excluding children whose CT WiZ record was created after their second birthday. Every cohort year is republished at each refresh.
- **Note**: Annual CT DPH School Immunization & Exemption Survey datasets (`8kid-pp5k`, `rsry-2bcn`) were separated into `schoolvax/schoolvax_ct`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_ct', project_dir = '.')
dcf::dcf_process('iis_ct', project_dir = '.')
```
