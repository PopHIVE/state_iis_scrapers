# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_id -> schoolvax/schoolvax_id)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual fall school compliance and exemption report for grades K, 1, 7, and 12 submitted by schools via the IRIS school reporting module, distinct from population-level IRIS IIS surveillance.
# =============================================================================
# Idaho IDHW School Immunization Report Ingestion
# Source: Idaho Department of Health & Welfare — School Immunization Report (Tableau Public)
#   https://public.tableau.com/views/IdahoSchoolImmunizationReport/Storyfinal
#   44 Counties + State Historical Series (2017-present)
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(readr)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Idaho FIPS lookup (State = "16", 44 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
id_fips <- all_fips %>%
  filter(state == "ID", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)
wb_base <- "https://public.tableau.com/views/IdahoSchoolImmunizationReport/"

fetch_id_csv <- function(sheet, q = list(`:showVizHome` = "no")) {
  r <- httr::GET(paste0(wb_base, sheet, ".csv"), query = q,
                 httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(r)
  readr::read_csv(I(httr::content(r, as = "text", encoding = "UTF-8")),
                  col_types = cols(.default = "c"), show_col_types = FALSE)
}

parse_pct <- function(x) suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))

cat("Fetching Idaho Statewide Year Trends (2017-present)...\n")
raw_trends <- fetch_id_csv("Yeartrends")
vroom::vroom_write(raw_trends, "raw/id_school_year_trends.csv.gz", delim = ",")

school_yrs <- sort(unique(na.omit(raw_trends$School_year)))
latest_sy <- tail(school_yrs, 1)
latest_time <- sprintf("20%s-09-01", substr(str_extract(latest_sy, "^20[0-9]{2}"), 3, 4))

cat("Fetching Idaho 44-County School Immunization & Exemption CSVs...\n")
co_list <- list()
for (sy in school_yrs) {
  df_sy <- tryCatch(fetch_id_csv("ByCountylight", list(School_year = sy, `:showVizHome` = "no")),
                    error = function(e) tibble())
  if (nrow(df_sy) > 0) {
    df_sy$queried_sy <- sy
    co_list[[sy]] <- df_sy
  }
}
raw_co_all <- bind_rows(co_list)
# Check whether ByCountylight varied by School_year or returned the latest year snapshot
distinct_sigs <- raw_co_all %>%
  group_by(queried_sy) %>%
  summarise(sig = paste(County, `Adqt(perc)`, collapse = "|"), .groups = "drop")
if (n_distinct(distinct_sigs$sig) == 1L) {
  raw_co_all <- raw_co_all %>% filter(queried_sy == latest_sy)
}
vroom::vroom_write(raw_co_all, "raw/id_school_by_county.csv.gz", delim = ",")

co_clean <- raw_co_all %>%
  filter(!is.na(County), nzchar(str_squish(County))) %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(County, "(?i)\\s+COUNTY$"))),
    start_yr = as.integer(substr(queried_sy, 1, 4)),
    time = sprintf("%04d-09-01", start_yr)
  ) %>%
  left_join(id_fips, by = "county_clean") %>%
  filter(!is.na(geography)) %>%
  transmute(
    geography,
    time,
    age = "School Entry (K/1/7/12)",
    schoolvax_all_req_rate = parse_pct(`Adqt(perc)`),
    schoolvax_total_exempt_rate = parse_pct(`Exempt (perc)`),
    schoolvax_dtap_exempt_rate = parse_pct(`DTap Exempt(perc)`),
    schoolvax_polio_exempt_rate = parse_pct(`Polio Exempt(perc)`),
    schoolvax_mmr_exempt_rate = parse_pct(`MMR Exempt(perc)`),
    schoolvax_hepb_exempt_rate = parse_pct(`HepB Exempt(perc)`),
    schoolvax_hepa_exempt_rate = parse_pct(`HepA Exempt(perc)`),
    schoolvax_varicella_exempt_rate = parse_pct(`VAR Exempt(perc)`),
    schoolvax_tdap_exempt_rate = parse_pct(`Tdap Exempt(perc)`),
    schoolvax_meningococcal_exempt_rate = parse_pct(`MengACWY Exempt(perc)`)
  )

st_clean <- raw_trends %>%
  mutate(
    start_yr = suppressWarnings(as.integer(substr(School_year, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    schoolvax_total_exempt_rate     = parse_pct(`Exempt (perc)`),
    schoolvax_total_exempt_med_rate = parse_pct(`Exempt_Med(perc)`),
    schoolvax_total_exempt_rel_rate = parse_pct(`Exempt_Rel(perc)`)
  ) %>%
  filter(!is.na(start_yr)) %>%
  group_by(time) %>%
  summarise(
    schoolvax_total_exempt_rate     = first(na.omit(schoolvax_total_exempt_rate)),
    schoolvax_total_exempt_med_rate = first(na.omit(schoolvax_total_exempt_med_rate)),
    schoolvax_total_exempt_rel_rate = first(na.omit(schoolvax_total_exempt_rel_rate)),
    .groups = "drop"
  ) %>%
  mutate(geography = "16", age = "School Entry (K/1/7/12)")

# Also add county-mean adequate rate to latest statewide row
latest_st_adqt <- round(mean(co_clean$schoolvax_all_req_rate[co_clean$time == max(co_clean$time)], na.rm = TRUE), 2)
st_clean <- st_clean %>%
  mutate(schoolvax_all_req_rate = ifelse(time == max(co_clean$time), latest_st_adqt, NA_real_))

data_id <- bind_rows(co_clean, st_clean) %>%
  relocate(geography, time, age, schoolvax_all_req_rate, schoolvax_total_exempt_rate,
           schoolvax_total_exempt_med_rate, schoolvax_total_exempt_rel_rate) %>%
  arrange(geography, time)

vroom::vroom_write(data_id, "standard/data.csv.gz", delim = ",")
cat("Saved ID standard/data.csv.gz:", nrow(data_id), "rows x", ncol(data_id), "cols\n")

raw_state <- list(
  rows = nrow(data_id),
  hash = digest::digest(data_id)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Idaho School Immunization ingestion complete!\n")
