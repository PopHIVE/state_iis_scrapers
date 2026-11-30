# =============================================================================
# California Immunization Registry (CAIR2) Data Ingestion
# Source: California Department of Public Health (CDPH) via CalHHS Open Data
#   Portal (CKAN: https://data.chhs.ca.gov)
#   1. County & Statewide COVID-19 Vaccinations (vaccine-progress-dashboard):
#      Active + archived seasonal county CAIR2 vaccination series (2020-01 to present),
#      aggregated to compact monthly snapshots & monthly dose totals across all
#      58 California counties + statewide ("06") -> standard/data_covid_county.csv.gz
#   2. Weekly Statewide COVID-19 & Seasonal Influenza Pure CAIR2 Doses by Age
#      (respiratory-virus-dashboard):
#      Extracts ONLY pure CAIR2 dose counts (COV_DOSE_COUNT, COV_CUMULATIVE_DOSE_COUNT,
#      FLU_DOSE_COUNT, FLU_CUMULATIVE_DOSE_COUNT) + CA DOF P-3 POP for California ("06")
#      across age cohorts (2024-07 to present), strictly excluding NIS-modelled
#      COV_VAX_COVERAGE / FLU_VAX_COVERAGE -> standard/data_respiratory_weekly.csv.gz
#   3. Bi-Weekly County & Statewide Mpox (JYNNEOS) CAIR2 Vaccinations
#      (cdph-mpox-dashboard-data) -> standard/data_mpox.csv.gz
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(readr)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

httr_cfg <- httr::config(ssl_verifypeer = FALSE)
ua <- httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)")

# Load California FIPS lookup ("06" + 58 counties "06001".."06115")
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ca_fips <- all_fips %>%
  filter(state == "CA", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

parse_any_date <- function(x) {
  s <- str_squish(as.character(x))
  d1 <- suppressWarnings(as.Date(s, format = "%Y-%m-%d"))
  d2 <- suppressWarnings(as.Date(s, format = "%m/%d/%Y"))
  coalesce(d1, d2)
}

resolve_ckan_url <- function(package_id, resource_id, fallback_url) {
  res_url <- tryCatch({
    resp <- httr::GET(
      "https://data.chhs.ca.gov/api/3/action/package_show",
      query = list(id = package_id),
      httr_cfg, ua, httr::timeout(45)
    )
    if (httr::status_code(resp) == 200L) {
      pj <- jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"))
      resources <- pj$result$resources
      idx <- which(resources$id == resource_id)
      if (length(idx) > 0L && nzchar(resources$url[[idx[[1L]]]])) {
        resources$url[[idx[[1L]]]]
      } else {
        fallback_url
      }
    } else {
      fallback_url
    }
  }, error = function(e) fallback_url)
  res_url
}

fetch_csv_tbl <- function(url) {
  resp <- httr::GET(url, httr_cfg, ua, httr::timeout(120))
  httr::stop_for_status(resp)
  readr::read_csv(
    I(httr::content(resp, as = "text", encoding = "UTF-8")),
    col_types = cols(.default = "c"),
    show_col_types = FALSE
  )
}

# =============================================================================
# PART 1: Monthly County & Statewide COVID-19 CAIR2 Series (2020-01 to present)
# =============================================================================
cat("Resolving & fetching California CAIR2 county COVID-19 datasets...\n")
url_cov_active <- resolve_ckan_url(
  "vaccine-progress-dashboard",
  "130d7ba2-b6eb-438d-a412-741bde207e1c",
  "https://data.chhs.ca.gov/dataset/e283ee5a-cf18-4f20-a92c-ee94a2866ccd/resource/130d7ba2-b6eb-438d-a412-741bde207e1c/download/covid19vaccinesbycounty.csv"
)
url_cov_2526 <- resolve_ckan_url(
  "vaccine-progress-dashboard",
  "3edc1d0e-93b1-4534-9966-7ecf9a244b31",
  "https://data.chhs.ca.gov/dataset/e283ee5a-cf18-4f20-a92c-ee94a2866ccd/resource/3edc1d0e-93b1-4534-9966-7ecf9a244b31/download/covid19vaccinesbycounty.csv"
)
url_cov_2425 <- resolve_ckan_url(
  "vaccine-progress-dashboard",
  "42d59aee-511c-4ac2-90af-b75962f6fc0f",
  "https://data.chhs.ca.gov/dataset/e283ee5a-cf18-4f20-a92c-ee94a2866ccd/resource/42d59aee-511c-4ac2-90af-b75962f6fc0f/download/tbl_vaccines_administered_by_county_20260106.csv"
)

raw_cov_active <- fetch_csv_tbl(url_cov_active)
raw_cov_2526   <- fetch_csv_tbl(url_cov_2526)
raw_cov_2425   <- fetch_csv_tbl(url_cov_2425)

vroom::vroom_write(raw_cov_active, "raw/ca_covid_county_active.csv.gz", delim = ",")
vroom::vroom_write(raw_cov_2526,   "raw/ca_covid_county_2526_archived.csv.gz", delim = ",")
vroom::vroom_write(raw_cov_2425,   "raw/ca_covid_county_2425_archived.csv.gz", delim = ",")
cat("  County COVID rows (active / 25-26 / 24-25):",
    nrow(raw_cov_active), "/", nrow(raw_cov_2526), "/", nrow(raw_cov_2425), "\n")

normalize_cov_county <- function(df, rank_id) {
  colnames(df) <- tolower(colnames(df))
  df %>%
    mutate(
      county_up = toupper(str_squish(county)),
      dt = parse_any_date(administered_date),
      total_doses_num  = suppressWarnings(as.numeric(total_doses)),
      cum_doses_num    = suppressWarnings(as.numeric(cumulative_total_doses)),
      cum_1dose_num    = suppressWarnings(as.numeric(cumulative_at_least_one_dose)),
      cum_full_num     = suppressWarnings(as.numeric(cumulative_fully_vaccinated)),
      cum_utd_num      = suppressWarnings(as.numeric(cumulative_up_to_date_count)),
      src_rank         = rank_id
    ) %>%
    left_join(ca_fips, by = c("county_up" = "county_clean")) %>%
    mutate(
      geography = ifelse(county_up == "ALL CA COUNTIES", "06", geography)
    ) %>%
    filter(!is.na(geography), !is.na(dt), dt >= as.Date("2020-12-01")) %>%
    select(
      geography, dt, src_rank,
      total_doses_num, cum_doses_num, cum_1dose_num, cum_full_num, cum_utd_num
    )
}

cov_all <- bind_rows(
  normalize_cov_county(raw_cov_active, 1L),
  normalize_cov_county(raw_cov_2526,   2L),
  normalize_cov_county(raw_cov_2425,   3L)
)

# Seasonal updated-vaccine recipients reset each respiratory vaccine rollout:
#   2024-08-22..2025-08-26 -> 2024-2025 table (rank 3)
#   2025-08-27..2026-08-25 -> 2025-2026 table (rank 2)
#   2026-08-26..present    -> active table (rank 1)
cov_utd_daily <- cov_all %>%
  filter(
    (src_rank == 3L & dt >= as.Date("2024-08-22") & dt <= as.Date("2025-08-26")) |
      (src_rank == 2L & dt >= as.Date("2025-08-27") & dt <= as.Date("2026-08-25")) |
      (src_rank == 1L & dt >= as.Date("2026-08-26"))
  ) %>%
  group_by(geography, dt) %>%
  summarise(seasonal_utd = first(na.omit(cum_utd_num)), .groups = "drop")

cov_daily <- cov_all %>%
  arrange(geography, dt, src_rank) %>%
  distinct(geography, dt, .keep_all = TRUE) %>%
  left_join(cov_utd_daily, by = c("geography", "dt")) %>%
  mutate(ym = format(dt, "%Y-%m"))

data_covid_county <- cov_daily %>%
  arrange(geography, dt) %>%
  group_by(geography, ym) %>%
  summarise(
    time                      = as.character(max(dt)),
    iis_covid_doses_count     = sum(total_doses_num, na.rm = TRUE),
    iis_covid_cum_doses_count = last(cum_doses_num),
    iis_covid_1dose_count     = last(cum_1dose_num),
    iis_covid_count           = last(cum_full_num),
    iis_covid_utd_count       = last(seasonal_utd),
    .groups = "drop"
  ) %>%
  select(
    geography, time,
    iis_covid_doses_count, iis_covid_cum_doses_count,
    iis_covid_1dose_count, iis_covid_count, iis_covid_utd_count
  ) %>%
  arrange(geography, desc(time))

stopifnot(!anyNA(data_covid_county$geography))
stopifnot(!anyNA(data_covid_county$time))
stopifnot(sum(duplicated(data_covid_county[, c("geography", "time")])) == 0L)

vroom::vroom_write(data_covid_county, "standard/data_covid_county.csv.gz", delim = ",")
cat("  Saved standard/data_covid_county.csv.gz:",
    nrow(data_covid_county), "rows x", ncol(data_covid_county), "cols\n")

# =============================================================================
# PART 2: Weekly Statewide COVID-19 & Flu Pure CAIR2 Doses by Age (rv-dashboard)
#   CRITICAL PROVENANCE: Exclude COV_VAX_COVERAGE & FLU_VAX_COVERAGE (CDC NIS
#   survey-rescaled estimates); retain ONLY pure CAIR2 counts + CA DOF P-3 POP.
# =============================================================================
cat("Resolving & fetching California Respiratory Virus Dashboard (CAIR2 weekly)...\n")
url_rv <- resolve_ckan_url(
  "respiratory-virus-dashboard",
  "00a147ba-0410-4699-9e34-fd18bbb7017d",
  "https://data.chhs.ca.gov/dataset/6724b36f-b89e-4fa7-9cbb-290526894511/resource/00a147ba-0410-4699-9e34-fd18bbb7017d/download/rv-dashboard.csv"
)
raw_rv <- fetch_csv_tbl(url_rv)
vroom::vroom_write(raw_rv, "raw/ca_rv_dashboard.csv.gz", delim = ",")
cat("  rv-dashboard rows:", nrow(raw_rv), "\n")

first_non_na <- function(x) {
  vals <- x[!is.na(x)]
  if (length(vals) == 0L) NA_real_ else vals[[1L]]
}

data_respiratory_weekly <- raw_rv %>%
  filter(str_squish(RPHO_REGION) == "California") %>%
  mutate(
    geography = "06",
    wk_dt = parse_any_date(WEEKENDING),
    time = as.character(wk_dt),
    season = str_squish(as.character(SEASON)),
    age_raw = str_squish(as.character(AGE_GRP)),
    age = ifelse(age_raw == "All Ages", "All", age_raw),
    iis_covid_doses_count     = suppressWarnings(as.numeric(COV_DOSE_COUNT)),
    iis_covid_cum_doses_count = suppressWarnings(as.numeric(COV_CUMULATIVE_DOSE_COUNT)),
    iis_flu_doses_count       = suppressWarnings(as.numeric(FLU_DOSE_COUNT)),
    iis_flu_cum_doses_count   = suppressWarnings(as.numeric(FLU_CUMULATIVE_DOSE_COUNT)),
    iis_pop                   = suppressWarnings(as.numeric(POP))
  ) %>%
  filter(
    !is.na(wk_dt),
    !is.na(season),
    !is.na(age),
    !(is.na(iis_covid_doses_count) & is.na(iis_covid_cum_doses_count) &
        is.na(iis_flu_doses_count) & is.na(iis_flu_cum_doses_count))
  ) %>%
  group_by(geography, time, season, age) %>%
  summarise(
    iis_covid_doses_count     = first_non_na(iis_covid_doses_count),
    iis_covid_cum_doses_count = first_non_na(iis_covid_cum_doses_count),
    iis_flu_doses_count       = first_non_na(iis_flu_doses_count),
    iis_flu_cum_doses_count   = first_non_na(iis_flu_cum_doses_count),
    iis_pop                   = first_non_na(iis_pop),
    .groups = "drop"
  ) %>%
  mutate(
    iis_covid_cum_doses_rate = ifelse(
      !is.na(iis_covid_cum_doses_count) & !is.na(iis_pop) & iis_pop > 0,
      round(iis_covid_cum_doses_count / iis_pop * 100, 2),
      NA_real_
    ),
    iis_flu_cum_doses_rate = ifelse(
      !is.na(iis_flu_cum_doses_count) & !is.na(iis_pop) & iis_pop > 0,
      round(iis_flu_cum_doses_count / iis_pop * 100, 2),
      NA_real_
    )
  ) %>%
  select(
    geography, time, season, age,
    iis_covid_doses_count, iis_covid_cum_doses_count, iis_covid_cum_doses_rate,
    iis_flu_doses_count, iis_flu_cum_doses_count, iis_flu_cum_doses_rate,
    iis_pop
  ) %>%
  arrange(geography, time, season, age)

stopifnot(!anyNA(data_respiratory_weekly$geography))
stopifnot(!anyNA(data_respiratory_weekly$time))
stopifnot(sum(duplicated(data_respiratory_weekly[, c("geography", "time", "season", "age")])) == 0L)

vroom::vroom_write(data_respiratory_weekly, "standard/data_respiratory_weekly.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory_weekly.csv.gz:",
    nrow(data_respiratory_weekly), "rows x", ncol(data_respiratory_weekly), "cols\n")

# =============================================================================
# PART 3: Bi-Weekly County & Statewide Mpox (JYNNEOS) CAIR2 Vaccinations
#   Note: CDPH reports 61 Local Health Jurisdictions (58 counties + 3 independent
#   city LHJs: Berkeley in Alameda County 06001; Long Beach and Pasadena in Los
#   Angeles County 06037). Sub-county city LHJs are summed into their parent
#   county FIPS so all 58 counties represent full county totals.
# =============================================================================
cat("Resolving & fetching California CDPH Mpox Dashboard (CAIR2 JYNNEOS)...\n")
url_mpox <- resolve_ckan_url(
  "cdph-mpox-dashboard-data",
  "8a6f589d-73c5-4f7c-a4c8-ef8c5d8bba82",
  "https://data.chhs.ca.gov/dataset/69277d43-70f9-4a8b-ad44-f12f9d1180a4/resource/8a6f589d-73c5-4f7c-a4c8-ef8c5d8bba82/download/mpox.csv"
)
raw_mpox <- fetch_csv_tbl(url_mpox)
vroom::vroom_write(raw_mpox, "raw/ca_mpox.csv.gz", delim = ",")
cat("  mpox rows:", nrow(raw_mpox), "\n")

mpox_metric_map <- c(
  "provider_doses_cumulative"  = "iis_mpox_doses_count",
  "recipient_doses_cumulative" = "iis_mpox_1dose_count",
  "recipient_doses_percent"    = "iis_mpox_rate"
)

sum_or_na <- function(x) {
  vals <- x[!is.na(x)]
  if (length(vals) == 0L) NA_real_ else round(sum(vals), 2)
}

data_mpox <- raw_mpox %>%
  filter(METRIC_NAME %in% names(mpox_metric_map)) %>%
  mutate(
    loc_lvl = toupper(str_squish(LOCATION_LEVEL)),
    loc_up  = toupper(str_squish(LOCATION)),
    strat_id_clean = ifelse(is.na(STRAT_ID), "", str_squish(STRAT_ID)),
    dt = parse_any_date(DATE),
    time = as.character(dt),
    val = suppressWarnings(as.numeric(METRIC_VALUE)),
    col = mpox_metric_map[METRIC_NAME]
  ) %>%
  filter(
    (loc_lvl == "STATE" & strat_id_clean %in% c("", "age_grp_8_cat")) |
      (loc_lvl == "LHJ" & strat_id_clean == "")
  ) %>%
  left_join(ca_fips, by = c("loc_up" = "county_clean")) %>%
  mutate(
    geography = case_when(
      loc_lvl == "STATE" & loc_up %in% c("CA", "CALIFORNIA") ~ "06",
      loc_lvl == "LHJ" & loc_up == "BERKELEY" ~ "06001",
      loc_lvl == "LHJ" & loc_up %in% c("LONG BEACH", "PASADENA") ~ "06037",
      TRUE ~ geography
    ),
    age = ifelse(strat_id_clean == "age_grp_8_cat", str_squish(STRAT_VALUE), "All")
  ) %>%
  filter(!is.na(geography), !is.na(dt), !is.na(col)) %>%
  group_by(geography, time, age, col) %>%
  summarise(val = sum_or_na(val), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  select(geography, time, age, iis_mpox_doses_count, iis_mpox_1dose_count, iis_mpox_rate) %>%
  arrange(geography, time, age)

stopifnot(!anyNA(data_mpox$geography))
stopifnot(!anyNA(data_mpox$time))
stopifnot(sum(duplicated(data_mpox[, c("geography", "time", "age")])) == 0L)

vroom::vroom_write(data_mpox, "standard/data_mpox.csv.gz", delim = ",")
cat("  Saved standard/data_mpox.csv.gz:", nrow(data_mpox), "rows x", ncol(data_mpox), "cols\n")

raw_state <- list(
  cov_active_rows = nrow(raw_cov_active),
  cov_2526_rows   = nrow(raw_cov_2526),
  cov_2425_rows   = nrow(raw_cov_2425),
  rv_rows         = nrow(raw_rv),
  mpox_rows       = nrow(raw_mpox),
  cov_active_hash = digest::digest(raw_cov_active),
  rv_hash         = digest::digest(raw_rv),
  mpox_hash       = digest::digest(raw_mpox)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("California CAIR2 ingestion complete!\n")
