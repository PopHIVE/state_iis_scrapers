# =============================================================================
# Colorado Immunization Information System (CIIS) Ingestion
# Source 1: CDPHE Routine County-Level CIIS Data (ArcGIS REST MapServer)
#   https://www.cohealthmaps.dphe.state.co.us/arcgis/rest/services/OPEN_DATA/cdphe_routine_county_level_immunization_data/MapServer/1
# Source 2: CDPHE Respiratory Virus CIIS Immunization Data (ArcGIS FeatureServer)
#   https://services3.arcgis.com/66aUo8zsujfVXRIT/arcgis/rest/services/CDPHE_Respiratory_Virus_Immunization_Data_(Tableau_Dashboard)/FeatureServer/0
# Note: CDPHE School & Child Care Immunization Data Reporting (SCCIDR) survey
#   data have been separated into schoolvax/schoolvax_co.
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

# Load Colorado FIPS lookup (State = "08", 64 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
co_fips <- all_fips %>%
  filter(state == "CO", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

# Paginated ArcGIS REST query helper
fetch_arcgis_all <- function(service_url, where = "1=1", page_size = 2000L) {
  out <- list()
  offset <- 0L
  httr_cfg <- httr::config(ssl_verifypeer = FALSE)
  repeat {
    resp <- httr::GET(
      paste0(service_url, "/query"),
      query = list(
        where = where,
        outFields = "*",
        returnGeometry = "false",
        resultOffset = offset,
        resultRecordCount = page_size,
        f = "json"
      ),
      httr_cfg,
      httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"),
      httr::timeout(60)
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

# =============================================================================
# PART 1: Routine Childhood (19-35mo) & Adolescent (13-17yr) CIIS Coverage
# =============================================================================
cat("Fetching Colorado CIIS routine county & statewide immunization data...\n")
routine_url <- "https://www.cohealthmaps.dphe.state.co.us/arcgis/rest/services/OPEN_DATA/cdphe_routine_county_level_immunization_data/MapServer/1"
raw_routine <- fetch_arcgis_all(routine_url, page_size = 1000L)
vroom::vroom_write(raw_routine, "raw/co_routine.csv.gz", delim = ",")
cat("  Routine rows:", nrow(raw_routine), "\n")

routine_vax_map <- c(
  "4:3:1:3:3:1:4 series"   = "iis_7series_rate",
  "4+ DTaP"                = "iis_dtap_rate",
  "3+ Polio"               = "iis_polio_rate",
  "1+ MMR"                 = "iis_mmr_rate",
  "3+ Hib"                 = "iis_hib_rate",
  "3+ Hep B"               = "iis_hepb_rate",
  "1+ Varicella"           = "iis_varicella_rate",
  "4+ PCV"                 = "iis_pcv_rate",
  "1+ Tdap"                = "iis_tdap_rate",
  "1+ MenACWY"             = "iis_meningococcal_rate",
  "UTD for HPV (Combined)" = "iis_hpv_rate",
  "UTD for HPV (Females)"  = "iis_hpv_female_rate",
  "UTD for HPV (Males)"    = "iis_hpv_male_rate"
)

parse_period_end <- function(tp) {
  end_part <- str_trim(sub("^.*-\\s*", "", tp))
  as.character(as.Date(end_part, format = "%B %d, %Y"))
}

data_routine <- raw_routine %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(as.character(county), "\\s+County$"))),
    time = parse_period_end(time_period),
    age = case_when(
      grepl("19-35", group_) ~ "19-35 Months",
      grepl("13-17", group_) ~ "13-17 Years",
      TRUE ~ as.character(group_)
    ),
    measure = routine_vax_map[vaccine],
    val = suppressWarnings(as.numeric(percent)) * 100
  ) %>%
  left_join(co_fips, by = "county_clean") %>%
  mutate(
    geography = ifelse(county_clean %in% c("COLORADO", "STATE", "STATEWIDE"), "08", geography),
    val = round(val, 2)
  ) %>%
  filter(!is.na(geography), !is.na(time), !is.na(measure)) %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: Respiratory Virus CIIS Coverage (COVID-19, Flu, RSV, Infant RSV mAb)
# =============================================================================
cat("Fetching Colorado CIIS respiratory virus immunization data...\n")
resp_url <- "https://services3.arcgis.com/66aUo8zsujfVXRIT/arcgis/rest/services/CDPHE_Respiratory_Virus_Immunization_Data_(Tableau_Dashboard)/FeatureServer/0"
raw_resp <- fetch_arcgis_all(
  resp_url,
  where = "category IN ('County','StateWide')",
  page_size = 2000L
)
vroom::vroom_write(raw_resp, "raw/co_respiratory.csv.gz", delim = ",")
cat("  Respiratory rows:", nrow(raw_resp), "\n")

resp_vax_map <- c(
  "COVID-19"            = "iis_covid_rate",
  "Flu"                 = "iis_flu_rate",
  "RSV"                 = "iis_rsv_rate",
  "Infant RSV antibody" = "iis_rsv_infant_rate"
)

max_season <- max(raw_resp$season, na.rm = TRUE)
data_respiratory <- raw_resp %>%
  filter(
    (category == "County" & level_ == "Current") |
      (category == "StateWide" & level_ == "TimeTrend") |
      (category == "StateWide" & level_ == "Current" & vaccine == "Infant RSV antibody")
  ) %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(as.character(metric), "\\s+County$"))),
    pub_dt = as.Date(publish_date, format = "%m/%d/%Y"),
    wk_dt = as.Date(date, format = "%m/%d/%Y"),
    end_yr = suppressWarnings(as.integer(paste0("20", substr(season, 6, 7)))),
    time = case_when(
      !is.na(wk_dt) ~ as.character(wk_dt),
      season == max_season & !is.na(pub_dt) ~ as.character(pub_dt),
      !is.na(end_yr) ~ sprintf("%04d-05-31", end_yr),
      !is.na(pub_dt) ~ as.character(pub_dt),
      TRUE ~ NA_character_
    ),
    age = ifelse(is.na(age_breakout) | age_breakout %in% c("None", ""), "All", as.character(age_breakout)),
    measure = resp_vax_map[vaccine],
    val = round(suppressWarnings(as.numeric(rate)) * 100, 2)
  ) %>%
  left_join(co_fips, by = "county_clean") %>%
  mutate(
    geography = ifelse(category == "StateWide" | county_clean %in% c("COLORADO", "STATEWIDE"), "08", geography)
  ) %>%
  filter(!is.na(geography), !is.na(time), !is.na(measure)) %>%
  group_by(geography, time, season, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  arrange(geography, time, season, age)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  routine_rows = nrow(raw_routine),
  resp_rows = nrow(raw_resp),
  routine_hash = digest::digest(raw_routine),
  resp_hash = digest::digest(raw_resp)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Colorado CIIS ingestion complete!\n")
