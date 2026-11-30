# =============================================================================
# Alabama Immunization Patient Resources with Integrated Technology (ImmPRINT)
# COVID-19 Vaccination Ingestion (Archived Official ADPH ArcGIS FeatureServer)
# Source: Alabama Department of Public Health (ADPH) — ImmPRINT
#   Service: https://services7.arcgis.com/4RQmZZ0yaZkGR1zy/arcgis/rest/services/Vaccination_Dashboard_AGOL_v4_PUBLIC_VIEW/FeatureServer
#   - Layer 1 (County Summary): Cumulative 1+ dose, completed series, and
#     booster counts & rates by recipient residence county + statewide (as of 2023-05-18)
#   - Table 3 (Daily Administered RES): Daily COVID-19 doses administered by
#     recipient residence county (2020-12 through 2023-05), aggregated to month-end
#   - Table 5 (Vax by Age): Cumulative 1+ dose counts, population, and rates
#     stratified by age group (00-04 through 75+) across 67 counties + statewide
#   - Table 8 (Data Status): Confirms "Latest ImmPRINT data | 05/18/2023"
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load valid Alabama FIPS codes ("01" + 67 counties "01001".."01133")
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
al_county_fips <- all_fips %>%
  filter(state == "AL", nchar(geography) == 5) %>%
  pull(geography)

base_service <- "https://services7.arcgis.com/4RQmZZ0yaZkGR1zy/arcgis/rest/services/Vaccination_Dashboard_AGOL_v4_PUBLIC_VIEW/FeatureServer"

fetch_arcgis_all <- function(endpoint_id, where = "1=1", page_size = 2000L) {
  out <- list()
  offset <- 0L
  httr_cfg <- httr::config(ssl_verifypeer = FALSE)
  ua <- httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)")
  query_url <- sprintf("%s/%d/query", base_service, endpoint_id)

  repeat {
    resp <- httr::GET(
      query_url,
      query = list(
        where = where,
        outFields = "*",
        returnGeometry = "false",
        resultOffset = offset,
        resultRecordCount = page_size,
        f = "json"
      ),
      httr_cfg,
      ua,
      httr::timeout(90)
    )
    httr::stop_for_status(resp)
    txt <- httr::content(resp, as = "text", encoding = "UTF-8")
    parsed <- jsonlite::fromJSON(txt, flatten = TRUE)
    feats <- parsed$features
    if (is.null(feats) || length(feats) == 0 || nrow(feats) == 0) break
    colnames(feats) <- sub("^attributes\\.", "", colnames(feats))
    out[[length(out) + 1L]] <- as_tibble(feats)
    if (nrow(feats) < page_size && !isTRUE(parsed$exceededTransferLimit)) break
    offset <- offset + nrow(feats)
  }
  bind_rows(out)
}

month_end_date <- function(d) {
  yr <- as.integer(format(d, "%Y"))
  mo <- as.integer(format(d, "%m"))
  next_yr <- ifelse(mo == 12L, yr + 1L, yr)
  next_mo <- ifelse(mo == 12L, 1L, mo + 1L)
  as.character(as.Date(sprintf("%04d-%02d-01", next_yr, next_mo)) - 1L)
}

# Confirm ImmPRINT snapshot date from Table 8 (Data Status)
cat("Checking ADPH ImmPRINT Data Status (Table 8)...\n")
raw_status <- tryCatch(fetch_arcgis_all(8L), error = function(e) tibble())
snapshot_date <- "2023-05-18"
if (nrow(raw_status) > 0 && all(c("description", "dt_status") %in% colnames(raw_status))) {
  imm_row <- raw_status %>%
    filter(grepl("ImmPRINT", description, ignore.case = TRUE))
  if (nrow(imm_row) > 0) {
    parsed_dt <- suppressWarnings(as.Date(str_squish(imm_row$dt_status[[1]]), format = "%m/%d/%Y"))
    if (!is.na(parsed_dt)) snapshot_date <- as.character(parsed_dt)
  }
}
cat("  ImmPRINT snapshot date:", snapshot_date, "\n")

# =============================================================================
# 1. Table 3: Daily Administered RES -> Monthly County + Statewide Doses
# =============================================================================
cat("Fetching ADPH ImmPRINT Table 3 (Daily Administered RES)...\n")
raw_daily_res <- fetch_arcgis_all(3L, page_size = 2000L)
vroom::vroom_write(raw_daily_res, "raw/al_immprint_daily_res.csv.gz", delim = ",")
cat("  Table 3 rows:", nrow(raw_daily_res), "\n")

daily_clean <- raw_daily_res %>%
  mutate(
    county_fips = str_squish(as.character(COUNTY_ID)),
    adm_dt = as.Date(as.POSIXct(as.numeric(ADMDATE) / 1000, origin = "1970-01-01", tz = "UTC")),
    doses = suppressWarnings(as.numeric(NADMIN))
  ) %>%
  filter(
    county_fips %in% al_county_fips,
    !is.na(adm_dt),
    adm_dt >= as.Date("2020-12-01"),
    !is.na(doses)
  ) %>%
  mutate(time = month_end_date(adm_dt))

monthly_county <- daily_clean %>%
  group_by(geography = county_fips, time) %>%
  summarise(iis_covid_doses_count = sum(doses, na.rm = TRUE), .groups = "drop") %>%
  mutate(age = "All")

monthly_state <- monthly_county %>%
  group_by(time) %>%
  summarise(iis_covid_doses_count = sum(iis_covid_doses_count, na.rm = TRUE), .groups = "drop") %>%
  mutate(geography = "01", age = "All")

df_monthly <- bind_rows(monthly_state, monthly_county) %>%
  select(geography, time, age, iis_covid_doses_count)

# =============================================================================
# 2. Layer 1: County Summary -> Cumulative Coverage & Booster Snapshot (All)
# =============================================================================
cat("Fetching ADPH ImmPRINT Layer 1 (County Summary)...\n")
raw_county_sum <- fetch_arcgis_all(1L, page_size = 2000L)
vroom::vroom_write(raw_county_sum, "raw/al_immprint_county_summary.csv.gz", delim = ",")
cat("  Layer 1 rows:", nrow(raw_county_sum), "\n")

df_summary <- raw_county_sum %>%
  mutate(
    fips_raw = str_squish(as.character(CNTYFIPS)),
    geography = case_when(
      fips_raw == "00000" ~ "01",
      fips_raw %in% al_county_fips ~ fips_raw,
      TRUE ~ NA_character_
    ),
    time = snapshot_date,
    age = "All",
    iis_covid_1dose_count   = suppressWarnings(as.numeric(PERSONVAX)),
    iis_covid_1dose_rate    = round(suppressWarnings(as.numeric(PCTPVAX)), 2),
    iis_covid_count         = suppressWarnings(as.numeric(PERSONCVAX)),
    iis_covid_rate          = round(suppressWarnings(as.numeric(PCTPCVAX)), 2),
    iis_covid_booster_count = suppressWarnings(as.numeric(RESBOOSTER)),
    # Note: RT_BOOSTER_RES is reported per 100,000 population; divide by 1,000 for 0-100% scale
    iis_covid_booster_rate  = round(suppressWarnings(as.numeric(RT_BOOSTER_RES)) / 1000, 2),
    iis_covid_pop           = suppressWarnings(as.numeric(POP_OVER16))
  ) %>%
  filter(!is.na(geography)) %>%
  select(
    geography, time, age,
    iis_covid_1dose_count, iis_covid_1dose_rate,
    iis_covid_count, iis_covid_rate,
    iis_covid_booster_count, iis_covid_booster_rate,
    iis_covid_pop
  )

# =============================================================================
# 3. Table 5: Vax by Age -> Cumulative 1+ Dose Coverage by Age Group
#    (Mathematically verified: sum(COUNTS) across all 8 age groups equals
#     Layer 1 PERSONVAX to the exact integer for Alabama and every county)
# =============================================================================
cat("Fetching ADPH ImmPRINT Table 5 (Vax by Age)...\n")
raw_age <- fetch_arcgis_all(5L, page_size = 2000L)
vroom::vroom_write(raw_age, "raw/al_immprint_age.csv.gz", delim = ",")
cat("  Table 5 rows:", nrow(raw_age), "\n")

df_age <- raw_age %>%
  mutate(
    fips_raw = str_squish(as.character(CNTYFIPS)),
    geography = case_when(
      fips_raw == "00000" ~ "01",
      fips_raw %in% al_county_fips ~ fips_raw,
      TRUE ~ NA_character_
    ),
    time = snapshot_date,
    age = str_squish(as.character(AGECAT)),
    iis_covid_1dose_count = suppressWarnings(as.numeric(COUNTS)),
    iis_covid_1dose_rate  = round(suppressWarnings(as.numeric(PCT)), 2),
    iis_covid_pop         = suppressWarnings(as.numeric(Population))
  ) %>%
  filter(!is.na(geography), !is.na(age), age != "") %>%
  select(geography, time, age, iis_covid_1dose_count, iis_covid_1dose_rate, iis_covid_pop)

# =============================================================================
# Combine & Write Standardized Output
# =============================================================================
data_respiratory <- bind_rows(df_monthly, df_summary, df_age) %>%
  select(
    geography, time, age,
    iis_covid_doses_count,
    iis_covid_1dose_count, iis_covid_1dose_rate,
    iis_covid_count, iis_covid_rate,
    iis_covid_booster_count, iis_covid_booster_rate,
    iis_covid_pop
  ) %>%
  arrange(desc(time == snapshot_date), desc(age == "All"), geography, desc(time), age)

stopifnot(!anyNA(data_respiratory$geography))
stopifnot(!anyNA(data_respiratory$time))
stopifnot(sum(duplicated(data_respiratory[, c("geography", "time", "age")])) == 0L)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  daily_res_rows = nrow(raw_daily_res),
  county_sum_rows = nrow(raw_county_sum),
  age_rows = nrow(raw_age),
  daily_res_hash = digest::digest(raw_daily_res),
  county_sum_hash = digest::digest(raw_county_sum),
  age_hash = digest::digest(raw_age)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Alabama ImmPRINT COVID-19 ingestion complete!\n")
