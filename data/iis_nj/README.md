# iis_nj (New Jersey — NJIIS Mpox JYNNEOS Vaccinations)

- **Verified State IIS Source**: New Jersey Department of Health (NJDOH) — New Jersey Immunization Information System (NJIIS) (*New Jersey Statistics: Mpox Cases and Vaccinations*)
- **URL**: https://www.nj.gov/health/mpox/dashboard/
- **Scope Note**: NJDOH publishes active NJIIS registry data publicly solely for Mpox (`JYNNEOS`) vaccinations (monthly statewide Dose 1, Dose 2, and total administered counts, plus cumulative county-of-residence counts across all 21 New Jersey counties). NJDOH does not publish a public routine or respiratory NJIIS dataset; mandatory annual school immunization status/audit survey data under N.J.A.C. 8:57-4 are housed separately in `schoolvax/schoolvax_nj`.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_nj', project_dir = '.')
dcf::dcf_process('iis_nj', project_dir = '.')
```
