# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_co -> schoolvax/schoolvax_co)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Colorado Department of Public Health and Environment (CDPHE) School and Child Care Immunization Data Reporting (SCCIDR) survey of enrolled child care, kindergarten, and K-12 students, distinct from population-level CIIS registry data.
# =============================================================================
# Colorado CDPHE School & Child Care Immunization Data Reporting (SCCIDR)
# Source: CDPHE School & Child Care Immunization Data (ArcGIS REST MapServer)
#   https://www.cohealthmaps.dphe.state.co.us/arcgis/rest/services/OPEN_DATA/cdphe_sccidr/MapServer/1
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

cat("Fetching Colorado School & Child Care county immunization data...\n")
school_url <- "https://www.cohealthmaps.dphe.state.co.us/arcgis/rest/services/OPEN_DATA/cdphe_sccidr/MapServer/1"
raw_school <- fetch_arcgis_all(
  school_url,
  where = "Metric IN ('Fully Immunized','Summary Compliant','Medical Exemption','Nonmedical Exemption')",
  page_size = 1000L
)
vroom::vroom_write(raw_school, "raw/co_school.csv.gz", delim = ",")
cat("  School rows:", nrow(raw_school), "\n")

school_cleaned <- raw_school %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(as.character(County), "\\s+COUNTY$"))),
    start_yr = suppressWarnings(as.integer(substr(Year, 1, 4))),
    time = ifelse(!is.na(start_yr), sprintf("%04d-09-01", start_yr), NA_character_),
    age = as.character(Survey_Type),
    enrollment = suppressWarnings(as.numeric(Enrollment)),
    val = round(suppressWarnings(as.numeric(Value_Percent)), 2),
    measure = case_when(
      Metric == "Fully Immunized" & Vaccine == "DTaP"      ~ "schoolvax_dtap_rate",
      Metric == "Fully Immunized" & Vaccine == "Tdap"      ~ "schoolvax_tdap_rate",
      Metric == "Fully Immunized" & Vaccine == "Polio"     ~ "schoolvax_polio_rate",
      Metric == "Fully Immunized" & Vaccine == "MMR"       ~ "schoolvax_mmr_rate",
      Metric == "Fully Immunized" & Vaccine == "HepB"      ~ "schoolvax_hepb_rate",
      Metric == "Fully Immunized" & Vaccine == "Hib"       ~ "schoolvax_hib_rate",
      Metric == "Fully Immunized" & Vaccine == "PCV"       ~ "schoolvax_pcv_rate",
      Metric == "Fully Immunized" & Vaccine == "Varicella" ~ "schoolvax_varicella_rate",
      Metric == "Fully Immunized" & Vaccine == "COVID"     ~ "schoolvax_covid_rate",
      Metric == "Summary Compliant"                        ~ "schoolvax_compliant_rate",
      Metric == "Medical Exemption" & Vaccine == "MMR"     ~ "schoolvax_mmr_exempt_med_rate",
      Metric == "Nonmedical Exemption" & Vaccine == "MMR"  ~ "schoolvax_mmr_exempt_rel_rate",
      TRUE ~ NA_character_
    )
  ) %>%
  left_join(co_fips, by = "county_clean") %>%
  mutate(
    geography = ifelse(county_clean %in% c("COLORADO", "STATE", "STATEWIDE"), "08", geography)
  ) %>%
  filter(!is.na(geography), !is.na(time), !is.na(measure))

enroll_df <- school_cleaned %>%
  group_by(geography, time, age) %>%
  summarise(enrollment = max(enrollment, na.rm = TRUE), .groups = "drop") %>%
  mutate(enrollment = ifelse(is.infinite(enrollment), NA_real_, enrollment))

data_school <- school_cleaned %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  left_join(enroll_df, by = c("geography", "time", "age")) %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(raw_school),
  hash = digest::digest(raw_school)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Colorado SCCIDR school & child care survey ingestion complete!\n")
