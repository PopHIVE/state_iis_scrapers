# iis_nh (New Hampshire — NHIIS COVID-19 Vaccinations Archive)

- **Verified State IIS Source**: New Hampshire Department of Health and Human Services (NH DHHS) — New Hampshire Immunization Information System (NHIIS) via NH WISDOM (*COVID-19 Vaccinations Archive*)
- **URL**: https://wisdom.dhhs.nh.gov/wisdom/dashboard.html?topic=covid-19&subtopic=public-health-emergency-data&indicator=covid-19-vaccinations-archive
- **Notes**: Monthly snapshot series (`2020-12-31` through `2023-05-10`) across all 10 New Hampshire counties (summing Manchester, Nashua, and Rest of Hillsborough into Hillsborough County `33011`) and statewide (`33`), stratified by age group (`<5` through `80+` and `All`) for individuals with at least 1 COVID-19 dose, completed primary series, and booster dose.

## Validation & Processing (`dcf`)
```r
dcf::dcf_check('iis_nh', project_dir = '.')
dcf::dcf_process('iis_nh', project_dir = '.')
```
