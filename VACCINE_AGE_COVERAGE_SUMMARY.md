# Summary of Captured Vaccines, Age Cohorts, and Most Recent Year by State

All values below are derived directly from the materialized `standard/*.csv.gz` datasets across the **48 verified State IIS projects** in `data/` (`46` states + DC + NYC; `4` states have no public State IIS data) and the **33 separated School & Childcare Survey projects** in `schoolvax/`.

> **Seasonal Date Convention**: Dashboards reporting cumulative respiratory-season totals (`2026–2027` season in `AZ`, `IL`, `NC`, `ND`, and `VT`) store the season end date (`2027-05-31`) in `time` and are shown below as **`2026` (`2026–27 season`)**. Where a state's Routine and Respiratory IIS files have different latest years, both are listed explicitly.

---

## 1. Vaccine Coverage Rollup Across All 48 State IIS Scrapers (`data/`)

| Vaccine / Series | # Jurisdictions (of 48) | Jurisdictions Capturing (`data/iis_*`) |
| :--- | :---: | :--- |
| **MMR** | **32** | `AK, CO, CT, DC, FL, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NM, NV, NY, NYC, OK, OR, RI, SD, TN, TX, UT, VA, VT, WA, WI, WV, WY` |
| **COVID-19** | **28** | `AK, AL, AZ, CA, CO, CT, DC, DE, GA, HI, ID, IN, KS, MA, MD, MI, MT, NC, ND, NH, NV, NY, OH, OK, OR, PA, VA, VT` |
| **Varicella** | **28** | `AK, CO, CT, FL, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NV, NYC, OK, OR, RI, SD, TN, UT, VA, VT, WA, WI, WV, WY` |
| **Hib** | **28** | `AK, CO, CT, FL, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NV, NYC, OK, OR, RI, SD, TN, UT, VA, VT, WA, WI, WV, WY` |
| **Childhood Series (`4:3:1:3:3:1:4`)** | **27** | `AK, CO, CT, FL*, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NM, NV, NYC, OK, OR, RI*, SD, TN, UT, VT, WA, WI, WY` *(FL = 6-series; RI = 4:3:1)* |
| **DTaP / DTP** | **27** | `AK, CO, CT, FL, GA, IA, IN, KY, LA, MI, MN, MT, ND, NV, NYC, OK, OR, RI, SD, TN, UT, VA, VT, WA, WI, WV, WY` |
| **Polio (`IPV`)** | **27** | `AK, CO, CT, FL, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NV, NYC, OK, OR, SD, TN, UT, VA, VT, WA, WI, WV, WY` |
| **PCV (Pediatric)** | **27** | `AK, CO, CT, FL, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NV, NYC, OK, OR, RI, SD, TN, UT, VA, VT, WA, WI, WY` |
| **Hepatitis B (`HepB`)** | **26** | `AK, CO, CT, FL, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NYC, OK, OR, SD, TN, UT, VA, VT, WA, WI, WV, WY` |
| **Influenza (Seasonal)** | **24** | `AZ, CA, CO, CT, DE, IL, IN, KS, MA, MI, NC, ND, NM, NV, NY, NYC, OK, OR, SC, SD, UT, VA, VT, WV` |
| **HPV** | **24** | `AK, CO, FL, GA, IA, IN, KY, LA, ME, MI, MN, MT, ND, NYC, OR, SD, TN, TX, UT, VT, WA, WI, WV, WY` |
| **Meningococcal (`MenACWY` / `MCV4`)** | **20** | `AK, CO, GA, IA, IN, KY, ME, MI, MN, MT, ND, OR, TN, TX, UT, VT, WA, WI, WV, WY` |
| **Tdap** | **19** | `AK, CO, GA, IA, IN, KY, MI, MN, MT, ND, OR, TN, TX, UT, VT, WA, WI, WV, WY` |
| **Hepatitis A (`HepA`)** | **16** | `AK, GA, IA, IN, KY, ME, MI, ND, NV, TN, UT, VA, WA, WI, WV, WY` |
| **RSV (Adult &/or Infant)** | **9** | `AZ, CO, DE, MI, NC, ND, NV, VT, WV` |
| **Zoster (Shingles)** | **9** | `AK, IA, IN, MI, ND, TN, UT, WI, WY` |
| **Adolescent Composite Series** | **9** | `AK, GA, IA, LA, MI, MN, MT, OR, WA` |
| **Pneumococcal (Adult)** | **8** | `AK, IN, KY, MI, ND, TN, UT, WI` |
| **Rotavirus** | **8** | `GA, MI, ND, TN, VA, WI, WV, WY` |
| **Meningococcal B (`MenB`)** | **5** | `MI, ND, SD, UT, WI` |
| **Mpox (`JYNNEOS`)** | **2** | `CA, NJ` |

---

## 2. State-by-State Summary Table: Verified State IIS (`data/iis_*`, All 52 Jurisdictions)

| Jurisdiction | Source Folder | Vaccines Captured (State IIS) | Age Cohorts Captured | Geography | Most Recent Year |
| :--- | :--- | :--- | :--- | :--- | :--- |
| **Alabama** | `data/iis_al` | COVID-19 (doses, 1+, primary, booster) | `00-04`, `05-11`, `12-17`, `18-24`, `25-49`, `50-64`, `65-74`, `75+`, `All` | 67 counties + State | **2023** *(archived `2023-05`)* |
| **Alaska** | `data/iis_ak` | **Routine** (quarterly VacTrAK report): 7-Series, DTaP, Polio, MMR (1+ & 2), Hib, HepB, Varicella (1+ & 2), PCV, HepA (2), Kindergarten Series, Adol Series, Tdap, MenACWY, HPV (1+ & 2+), Zoster, Pneumococcal<br>**Resp**: COVID-19 | **Routine**: `19-35m`, `5-6y`, `13-17y`, `18+`, `50+`, `65+`<br>**Resp**: `12-18y`, `18+`, `65+`, `All` | **Routine**: Anchorage + Mat-Su + State<br>**Resp**: 25 boroughs + State | **2026** *(Routine `2026-09`, quarters from `2024-03`; COVID `2023-01`)* |
| **Arizona** | `data/iis_az` | COVID-19, Influenza, RSV | All ages (overall seasonal) | 15 counties + State | **2026** *(`2026–27` season)* |
| **Arkansas** | — | *None (WebIZ is provider-only)* | — | — | — |
| **California** | `data/iis_ca` | COVID-19, Influenza, Mpox (`JYNNEOS`) | **COVID/Flu weekly**: `0-4`, `5-17`, `18-64`, `>64`, `All`<br>**Mpox**: `<16`, `16-24`..`65+`, `All`<br>**COVID county**: All ages | 58 counties + State *(Flu: State)* | **2026** *(`2026-11`)* |
| **Colorado** | `data/iis_co` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, Varicella, PCV, Tdap, MenACWY, HPV<br>**Resp**: COVID-19, Flu, RSV (Adult & Infant) | **Routine**: `19-35m`, `13-17y`<br>**Resp**: `0-7m`, `8-19m`, `6m-17y`, `18-64`, `50-74`, `60-74`, `65+`, `75+`, `All` | 64 counties + State | **2026** *(Resp `2026-11`; Routine `2025`)* |
| **Connecticut** | `data/iis_ct` | **Childhood** (Early Childhood Vaccination Report): 7-Series, DTaP, Polio, MMR, Hib, HepB, Varicella, PCV<br>**Resp**: COVID-19, Influenza | **Childhood**: `24m` (by age 2; cohorts turning 2 in 2023–2025)<br>**Resp**: `Infants`, `0-9`, `10-19`, `20-29`, `30-39`, `40-49`, `50-59`, `60-69`, `60+`, `70-79`, `80+`, `All` | State | **2025** *(Childhood `2025` cohort; Resp `2024-05`)* |
| **Delaware** | `data/iis_de` | COVID-19, Influenza, RSV (doses) | `0-4`, `5-11`, `12-17`, `18-34`, `35-49`, `50-64`, `65+`, `All` | 3 counties + State | **2026** *(`All`: `2026-10`; Age bands: `2025`)* |
| **District of Columbia** | `data/iis_dc` | **MMR** (2+ doses; monthly dashboard, hand-transcribed)<br>**Resp**: COVID-19 | **MMR**: `5y` (+ District-wide Race, Ethnicity, Sex)<br>**Resp**: `0-4`, `5-11`, `12-15`, `16-19`, `20-44`, `46-64`, `65+`, `All` | District-wide (`11`) | **2026** *(MMR `2026-12`, monthly from `2026-02`; COVID archived `2023-07`)* |
| **Florida** | `data/iis_fl` | Basic `4:3:1:3:3:1` Series *(flagged 24-county SHOTS sample)*, HPV (1+ dose); DTaP, IPV, MMR, Hib, HepB, Varicella, PCV *(flagged sample survey, statewide, 2001–2020)* | `24m`, `9-17y` | 67 counties + State *(24m series: 24 counties + State; 24m by vaccine: State)* | **2025** *(`24m` series: `2025`; by vaccine: `2020`; `9-17y` HPV: `2024`)* |
| **Georgia** | `data/iis_ga` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, HepA, Varicella, PCV, Rotavirus, Adol Series, Tdap, MenACWY, HPV<br>**Resp**: COVID-19 | **Routine**: `19-35m`, `13-17y`<br>**Resp**: All ages | 159 counties + State | **2025** *(Routine `2025`; COVID `2024-05`)* |
| **Hawaii** | `data/iis_hi` | COVID-19 (weekly/cum doses, 1+, primary, bivalent, 2023–24 & 2024–25 formulas) | `6mo-4`, `5-11`, `12-17`, `18-24`, `25-39`, `40-49`, `50-64`, `65-74`, `75+`, `All` | 4 counties + State | **2025** *(archived `2025-06`)* |
| **Idaho** | `data/iis_id` | COVID-19 (daily doses, 1+, primary, bivalent booster) | `0-4`, `5-11`, `12-15`, `16-17`, `18-24`, `25-34`, `35-44`, `45-54`, `55-64`, `65-74`, `75-84`, `85+`, `0-17`, `18-64`, `65+`, `All` | 44 counties + State | **2025** *(archived `2025-05`)* |
| **Illinois** | `data/iis_il` | Influenza | All ages | 99 counties + State | **2026** *(`2026–27` season)* |
| **Indiana** | `data/iis_in` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, Varicella, PCV, HPV (1+ & UTD), MenACWY, Tdap, HepA, Pneumo, Zoster<br>**Resp**: Influenza, COVID-19 | **Routine**: `19-35m`, `9-12y`, `13-18y`, `19-26y`, `27-49y`, `50-64y`, `65+`<br>**Resp**: `12-24m`, `6m-8y`, `9-18y`, `19-26y`..`65+`, `All` | 92 counties + State | **2026** *(Routine & Adult Flu `2026-09`; Ped Flu `2024`; COVID `2023`)* |
| **Iowa** | `data/iis_ia` | 7-Series, DTaP, IPV, MMR, Hib, HepB, Varicella, PCV, Teen Series, Tdap, MenACWY, HepA, HPV, Zoster | `Infant` (24m), `Teen` (13–15y), `Adult` (19–64y), `Senior` (50+ Zoster) *(wide cols)* | 98 counties + State | **2025** *(`2025-12`)* |
| **Kansas** | `data/iis_ks` | Influenza (8 seasons), COVID-19 (6 formulas) | `0-17` / `Under 18`, `18-64`, `65+`, `All` | 105 counties + State | **2026** *(`2026-11`, `2026–27` season)* |
| **Kentucky** | `data/iis_ky` | 7-Series, DTaP, Polio, MMR, Hib, HepB, HepA, Varicella, PCV, Tdap, MenACWY, HPV (1+ & UTD), Pneumococcal | `2y`, `6y`, `13y`, `17y`, `65+` | 120 counties + State | **2025** *(`2025-12`)* |
| **Louisiana** | `data/iis_la` | 7-Series, DTaP, HepB, Hib, IPV, MMR, PCV, Varicella, Teen Series, HPV | `Infant` (24–35m), `Teen` (13–17y) *(wide cols)* | 64 parishes + State | **2024** *(`2024-12`)* |
| **Maine** | `data/iis_me` | 7-Series, Polio, MMR, Hib, HepB, HepA, Varicella, PCV, MenACWY, HPV | `19-35m`, `4-5y`, `13-17y`, `19+` | 16 counties + State | **2024** *(`2024-12`)* |
| **Maryland** | `data/iis_md` | COVID-19 (vaccinated / doses) | All ages | 24 jurisdictions + State | **2023** *(archived `2023-04`)* |
| **Massachusetts** | `data/iis_ma` | COVID-19, Influenza | All ages | 14 counties + State | **2026** *(`2026-11`)* |
| **Michigan** | `data/iis_mi` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB (+birth), HepA, Varicella, PCV, Rotavirus, Adol Series, Tdap, MenACWY, MenB, HPV, Pneumo, Zoster<br>**Resp**: COVID-19, Flu, RSV | **Routine**: `19-35m`, `13-17y`, `Adults`<br>**Resp**: `0-4`, `5-17`, `18-49`, `50-64`, `50-74`, `65-74`, `75+`, `All` | 83 counties + State | **2026** *(Resp `2026-11`; Routine `2026-06`)* |
| **Minnesota** | `data/iis_mn` | Infant/Child/Teen Series, DTaP, IPV, MMR, Hib, HepB, Varicella, PCV, Tdap, MenACWY, HPV (1+ & UTD) | `infant` (24m), `child` (6y), `teen` (13y) | 87 counties + State (+ Race/Eth) | **2023** *(birth-cohort year: `2023` infant, `2019` child, `2012` teen)* |
| **Mississippi** | — | *None (MIIX is provider-only; see `schoolvax_ms`)* | — | — | — |
| **Missouri** | — | *None (ShowMeVax is provider-only; see `schoolvax_mo`)* | — | — | — |
| **Montana** | `data/iis_mt` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, Varicella, PCV, Adol Series, Tdap, MenACWY, HPV (1+ & UTD)<br>**Resp**: COVID-19 | **Routine**: `24-35m`, `13y`<br>**Resp**: Eligible pop | 56 counties + State *(Routine: 53 + State)* | **2023** *(COVID `2023-05`; Routine `2019-12`)* |
| **Nebraska** | — | *None (NESIIS is client-lookup only; see `schoolvax_ne`)* | — | — | — |
| **Nevada** | `data/iis_nv` | **Routine**: 7-Series<br>**24m (2023 Landscape Report, Table 18)**: DTaP (3+ & 4+), Polio, MMR, Hib (primary & full), Varicella, PCV (3+ & 4+), HepA, 7-Series<br>**Resp**: Influenza, COVID-19, RSV | **Routine**: `19-35m`, `24m`<br>**Resp**: All ages | 17 counties + State *(24m: State)* | **2025** *(Resp `2025-10`; Routine `2025`; 24m `2019–2021`)* |
| **New Hampshire** | `data/iis_nh` | COVID-19 (1+ dose, primary complete, booster) | `<5`, `5-11`, `12-19`, `20-29`, `30-39`, `40-49`, `50-59`, `60-69`, `70-79`, `80+`, `All` | 10 counties + State | **2023** *(archived `2023-05`)* |
| **New Jersey** | `data/iis_nj` | Mpox (`JYNNEOS` Dose 1, Dose 2, Total) | All eligible ages | 21 counties + State | **2026** *(`2026-11`)* |
| **New Mexico** | `data/iis_nm` | **Routine**: 7-Series<br>**MMR** (1+ & 2 doses; measles dashboard)<br>**Resp**: Influenza | **Routine/Resp**: `0-18y`<br>**MMR**: `1-4y`, `4-6y`, `6-12y`, `12-18y`, `1-18y`, `18+` | 33 counties + State *(MMR: 33 counties)* | **2026** *(MMR `2026-12` snapshots; Routine/Resp `2024`)* |
| **New York City** | `data/iis_nyc` | **Routine**: 7-Series, DTaP, HepB, Hib, IPV, MMR, PCV, Varicella, HPV<br>**Resp**: Influenza | `infant` (24–35m routine; 6m–4y flu), `child` (5–12y flu), `teen` (13–17y) | 5 boroughs + Citywide Race | **2026** *(Routine `2026-06`; Flu `2025-12`)* |
| **New York State** | `data/iis_ny` | **MMR** (1+ dose; annual county table)<br>**Resp**: COVID-19, Influenza (weekly doses) | **MMR**: `24-35m`<br>**Resp**: All ages | Non-NYC counties | **2026** *(MMR `2026-01`, editions from `2024-01`; Resp `2025-05`)* |
| **North Carolina** | `data/iis_nc` | COVID-19, Influenza, RSV (Adult & Infant) | `Infants/Ped`, `0-4`, `5-11`, `12-17`, `18-64`, `60+`, `65+` | 100 counties + State | **2026** *(`2026–27` season)* |
| **North Dakota** | `data/iis_nd` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, HepA, Varicella, PCV, Rotavirus, Tdap, MenACWY (1+ & 2+), MenB (1+ & UTD), HPV (1+ & UTD), Pneumo, RSV (`60-74`/`75+`), Zoster (1+ & UTD)<br>**Resp**: COVID-19, Flu | **Routine**: `19-35m`, `13-17y`, `Adults` (`19+`/`50+`/`60+`/`65+`/`75+`)<br>**Resp**: `6m-4y`, `5-12y`, `13-18y`, `19-49y`, `50-64y`, `65+`, `6m+` | 53 counties (+ State in Resp) | **2026** *(Routine `2026-09`; Resp `2026–27` season)* |
| **Ohio** | `data/iis_oh` | COVID-19 | All ages | 88 counties + State | **2026** *(`2026-11`)* |
| **Oklahoma** | `data/iis_ok` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, Varicella, PCV<br>**Resp**: Influenza, COVID-19 | **Routine**: `36m`<br>**Resp**: `18+` | 77 counties + State | **2026** *(Resp `2026-09`; Routine `2025`)* |
| **Oregon** | `data/iis_or` | 7-Series, DTaP, IPV, MMR, Hib, HepB, Varicella, PCV, Teen Series, Tdap, MenACWY, HPV (1+ & UTD), Teen Flu & COVID-19 | `ec` (2y), `teen` (13–17y) *(separate files)* | 35 counties + State | **2025** *(`2025-12`)* |
| **Pennsylvania** | `data/iis_pa` | COVID-19 | All ages | 67 counties + State | **2023** *(archived `2023-06`)* |
| **Rhode Island** | `data/iis_ri` | `4:3:1` Series, DTaP, Hib, MMR, Varicella, PCV | `6m`, `18m`, `24m` | State | **2025** *(`2025-12`)* |
| **South Carolina** | `data/iis_sc` | Influenza | `6m-18y`, `19-64y`, `65+`, `All` | State | **2026** *(`2026-10`)* |
| **South Dakota** | `data/iis_sd` | **Routine**: 7-Series, MMR, DTaP, Polio, Hib, HepB, Varicella, PCV, HPV, MenB<br>**Resp**: Influenza | **Routine**: `24m`, `13y`, `17y`, `13-17y`<br>**Resp**: Adults | 66 counties + State *(antigens: 66 counties)* | **2026** *(Flu `2026-11`; Routine `2025`)* |
| **Tennessee** | `data/iis_tn` | Daycare/KG Series, DTaP, IPV, MMR, Hib, HepB, HepA, Varicella, PCV, Rotavirus, HPV, MenACWY, Tdap, Pneumo, Zoster | `child` (2–3y), `school` (4–6y), `teen` (11–17y), `adult` (18–64y), `senior` (65+) *(wide cols)* | 95 counties | **2025** *(`2025-03`)* |
| **Texas** | `data/iis_tx` | MMR, HPV, MenACWY (`MCV4`), Td/Tdap, All Other Doses | `0-24m`, `2-8y`, `9-17y`, `18+` | 254 counties | **2026** *(`2026-07`)* |
| **Utah** | `data/iis_ut` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, HepA, Varicella, PCV, Tdap, MenACWY (1+ & 2+), MenB, HPV (1+ & UTD), Pneumo, Zoster<br>**Resp**: Influenza (seasonal & ever) | **Routine**: `<=3m`, `<=5m`, `<=13m`, `<=19m`, `<24m`, `24-35m`, `12-17y`, `16-17y`, `>=19y`, `>=50y`<br>**Resp**: `<=18y`, `>=19y` | 7 single-county LHDs + State (`49`) | **2025** *(`2025-12`)* |
| **Vermont** | `data/iis_vt` | **Routine**: 7-Series, DTaP, Polio, MMR, Hib, HepB, Varicella, PCV, Tdap, MenACWY, HPV (1+ & UTD)<br>**Resp**: COVID-19, Flu, COVID+Flu, Infant RSV | **Routine**: `Age 2`, `Age 15`<br>**Resp**: `<8m`, `8-19m`, `0-19m`, `0-4`, `5-12`, `13-17`, `18-29`, `30-49`, `50-64`, `65+`, `Pregnant`, `All` | 14 counties + State | **2026** *(Resp `2026–27` season; Routine `2024`)* |
| **Virginia** | `data/iis_va` | **Childhood**: MMR (1+ & 2), Varicella (1+ & 2), HepA (1+ & 2), HepB (birth & series), Hib, PCV, Rotavirus, DTaP (+UTD), Polio (+UTD)<br>**Resp**: COVID-19, Influenza | **Childhood**: `2y`, `5y`, `7y` (+ statewide Sex & Race/Eth)<br>**Resp**: `0-4`, `5-11`, `12-17`, `18-30`, `31-49`, `50-64`, `65+` (+ Sex & Race/Eth) | 133 localities + State | **2026** *(Childhood `2026-12` weekly snapshots; Resp `2026-11`)* |
| **Washington** | `data/iis_wa` | Age Series, DTaP, IPV, MMR, Hib, HepB, HepA, Varicella, PCV, Tdap, MenACWY, HPV | `infant` (19–35m), `child` (4–6y), `pread` (9–10y), `preteen` (11–12y), `teen` (13–17y) | 39 counties + State Race/Eth | **2026** *(`2026-06`)* |
| **West Virginia** | `data/iis_wv` | DTaP/Tdap, Polio, MMR, Hib, HepB, HepA, Varicella, Rotavirus, HPV, MenACWY, Influenza, RSV (clients & doses) | All ages | 55 counties + State | **2026** |
| **Wisconsin** | `data/iis_wi` | **Child/Adol**: 7-Series, DTaP, Polio, MMR, Hib, HepB, HepA (1+ & 2), Varicella, PCV, Rotavirus, HPV (1+ & complete), Tdap, MenACWY (1+ & UTD), MenB (1+ & 2)<br>**Adult**: HepA, HepB (1+ & UTD), HPV, Pneumococcal, Td/Tdap, Tdap, Zoster | **Child/Adol**: `24m`, `13y`, `13-18y`, `17-18y`, `18y`<br>**Adult**: `19-26y`, `19-49y`, `19-59y`, `19-64y`, `50+` | 72 counties + State *(Child/Adol 2025: + State Race/Eth, Sex, SVI)* | **2025** *(`2025-12`; Child/Adol from `2013`, 2023+ not comparable to earlier years)* |
| **Wyoming** | `data/iis_wy` | 7-Series, DTaP, Polio, MMR, Hib, HepB, HepA, Varicella, PCV, Rotavirus, Tdap, MenACWY, HPV (1+ & UTD), Zoster | `19-35m`, `13-17y`, `Adults` | 23 counties + State | **2025** *(`19-35m`/`13-17y`: `2025`; `Adults`: `2024`)* |

---

## 3. Companion Summary Table: Separated School & Childcare Surveys (`schoolvax/schoolvax_*`, 33 States)

| State | Source Folder | Vaccines & Exemption Metrics Captured (`schoolvax_*`) | Grades / Cohorts Captured | Most Recent School Year |
| :--- | :--- | :--- | :--- | :--- |
| **Alabama** | `schoolvax/schoolvax_al` | All Required (UTD COI), Med/Rel/Total Exemptions | Kindergarten *(labeled `K-12 Total`)* | **2024–2025** (`2024-09`) |
| **Arizona** | `schoolvax/schoolvax_az` | DTaP, Polio, MMR, Hib, HepB, HepA, Varicella, Tdap, MenACWY, Med/Total Exemptions | Child Care, Kindergarten, Grade 6 | **2025–2026** (`2025-09`) |
| **California** | `schoolvax/schoolvax_ca` | All Required (UTD), DTaP, Polio, MMR, HepB, Varicella | Kindergarten | **2022–2023** |
| **Colorado** | `schoolvax/schoolvax_co` | Compliant %, DTaP, Polio, MMR (+Med/Rel Exempt), Hib, HepB, Varicella, PCV, Tdap, COVID-19 | Child Care/Preschool, Kindergarten, K–12 | **2025–2026** (`2025-09`) |
| **Connecticut** | `schoolvax/schoolvax_ct` | All Required, DTaP, Polio, MMR, HepB, HepA, Varicella, Tdap, MenACWY, Flu, Med/Rel/Total Exemptions | Pre-K, Kindergarten, Grade 7 | **2025–2026** (`2025-09`) |
| **Delaware** | `schoolvax/schoolvax_de` | All Required, Noncompliant, Med/Rel/Total Exemptions | Kindergarten | **2022–2023** (`2022-09`) |
| **Florida** | `schoolvax/schoolvax_fl` | All Required (Complete Immunizations) | Kindergarten | **2025–2026** (`2025-09`) |
| **Hawaii** | `schoolvax/schoolvax_hi` | All Required, Med/Rel/Total Exemptions | Kindergarten, Grade 7, K–12 Total | **2025–2026** (`2025-09`) |
| **Idaho** | `schoolvax/schoolvax_id` | All Required, Med/Rel/Total Exemptions, Antigen Exemption % (DTaP, Polio, MMR, HepB, HepA, Var, Tdap, MenACWY) | School Entry (K/1/7/12) | **2025–2026** (`2025-09`) |
| **Indiana** | `schoolvax/schoolvax_in` | DTaP, IPV, MMR, HepB, HepA, Varicella, Tdap, MenACWY | Grades K, 1, 6, 7, 12 | **2024–2025** (`2025-06`) |
| **Kansas** | `schoolvax/schoolvax_ks` | All Required, DTaP, Polio, MMR, Hib, HepB, HepA, Varicella, PCV, Med/Rel/Total Exemptions | Kindergarten | **2025–2026** (`2025-09`) |
| **Maine** | `schoolvax/schoolvax_me` | DTaP, Polio, MMR, Varicella, Tdap, MenACWY, Med/Rel/Phil/Total Exemptions | Kindergarten, Grade 7, Grade 12 | **2024–2025** (`2024-09`) |
| **Maryland** | `schoolvax/schoolvax_md` | DTaP, Polio, MMR, HepB, Varicella, Med/Rel/Total Exemptions | Kindergarten | **2025–2026** (`2025-09`) |
| **Massachusetts** | `schoolvax/schoolvax_ma` | DTaP, IPV, MMR, Hib, HepB, Tdap | Childcare/Preschool, Kindergarten, Grade 7 *(wide cols)* | **2025–2026** (`2026-06`) |
| **Michigan** | `schoolvax/schoolvax_mi` | All Required, Total Waivers/Exemptions | Child Care, Kindergarten, Grade 7, School Entry All | **2025–2026** (`2026-06`) |
| **Mississippi** | `schoolvax/schoolvax_ms` | All Required (Form 121), Med/Rel Exemption Counts | Kindergarten, K–12 Total | **2025–2026** (`2025-09`) |
| **Missouri** | `schoolvax/schoolvax_mo` | DTaP, Polio, MMR, HepB, Varicella, Tdap, MenACWY (+Med/Rel Exempt % per antigen) | School Entry / Grade 8 combined | **2025–2026** (`2025-09`) |
| **Nebraska** | `schoolvax/schoolvax_ne` | DTaP, Polio, MMR, HepB, Varicella, Tdap, Med/Rel Exemptions | School Entry (K/1), 7th Grade, Transfers | **2025–2026** (`2025-09`) |
| **Nevada** | `schoolvax/schoolvax_nv` | DTaP, Polio, MMR, HepB, HepA, Varicella, Tdap, MenACWY, Med/Rel/Total Exemptions | Kindergarten, Grade 7, Grade 12 | **2025–2026** (`2025-09`) |
| **New Hampshire** | `schoolvax/schoolvax_nh` | All Required, DTaP, Polio, MMR, Hib, HepB, Varicella, Med/Rel/Total Exemptions | Childcare (`19-59m`), Preschool, K, Grade 7, K–12 | **2025–2026** (`2025-09`) |
| **New Jersey** | `schoolvax/schoolvax_nj` | All Required, Provisional, Noncompliant, Religious Exemptions | Kindergarten, 6th Grade, All Surveyed | **2024–2025** (`2024-09`) |
| **New Mexico** | `schoolvax/schoolvax_nm` | Approved Student Exemptions (Count & %) | Students (`<=18y`) | **2024** (`2024-09`) |
| **North Carolina** | `schoolvax/schoolvax_nc` | All Required, Provisional, Noncompliant, Med/Rel Exemptions | Kindergarten | **2024–2025** (`2024-09`) |
| **North Dakota** | `schoolvax/schoolvax_nd` | DTaP, Polio, MMR, HepB, Varicella, Tdap, MenACWY, Med/Rel/Personal Exemptions | Kindergarten, Grade 7, Grade 11 | **2025–2026** (`2025-09`) |
| **Ohio** | `schoolvax/schoolvax_oh` | All Required, Med/Non-Med/Total Exemptions | Kindergarten *(Statewide)* | **2025–2026** (`2025-09`) |
| **Oklahoma** | `schoolvax/schoolvax_ok` | All Required, DTaP, Polio, MMR, HepB, HepA, Varicella, Med/Non-Med/Total Exemptions | Kindergarten | **2025–2026** (`2025-09`) |
| **Oregon** | `schoolvax/schoolvax_or` | Series, DTaP, IPV, MMR, Hib, HepB, HepA, Varicella | Preschool/Child Care & K–12 *(separate files)* | **2024–2025** (`2025-06`) |
| **Pennsylvania** | `schoolvax/schoolvax_pa` | DTaP, Polio, MMR, HepB, Varicella, Tdap, MenACWY, Med/Rel/Phil/Total Exemptions | Kindergarten, Grade 7, Grade 12 | **2025–2026** (`2025-09`) |
| **Rhode Island** | `schoolvax/schoolvax_ri` | All Required, DTaP, Polio, MMR, HepB, Varicella, PCV, Tdap, HPV, Flu, Religious Exemptions | Child Care (`19-59m`), K, Grades 7, 8, 9, 12 | **2025–2026** (`2025-09`; Child Care `2023`) |
| **South Carolina** | `schoolvax/schoolvax_sc` | All Required (45-Day Compliance %) | K–12 Total | **2025–2026** (`2025-09`) |
| **South Dakota** | `schoolvax/schoolvax_sd` | HepA, HepB, Tdap, MenACWY, Med/Rel/Total Exemptions | Kindergarten / Grade 6 | **2025–2026** (`2025-09`) |
| **Utah** | `schoolvax/schoolvax_ut` | All Required, DTaP, Polio, MMR, HepB, HepA, Varicella, Tdap, MenACWY, Total Exemptions | Kindergarten, Grade 7 | **2025–2026** (`2025-09`) |
| **Vermont** | `schoolvax/schoolvax_vt` | All Required, DTaP, Polio, MMR, HepB, Varicella, Provisional, Med/Rel Exemptions | Kindergarten, K–12 | **2025–2026** (`2025-09`) |
