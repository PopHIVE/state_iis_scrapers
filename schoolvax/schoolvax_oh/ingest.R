# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_oh -> schoolvax/schoolvax_oh)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Ohio Department of Health Kindergarten Immunization Assessment (2017-present), distinct from population-level ImpactSIIS registry surveillance.
# =============================================================================
# Ohio ODH Annual Kindergarten Immunization Assessment Ingestion
# Source: ODH Kindergarten Immunization Assessment Dashboard (Tableau Server)
#   https://analytics.das.ohio.gov/t/ODHDPPUB/views/BID-KindergartenImmunizationAssessment/0_LandingPage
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

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_oh_csv <- function(url) {
  resp <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(resp)
  txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  readr::read_csv(I(txt), col_types = readr::cols(.default = "c"), show_col_types = FALSE)
}

parse_num <- function(x) {
  suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))
}

scale_pct <- function(x) {
  v <- parse_num(x)
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

cat("Fetching Ohio ODH Kindergarten Immunization Assessment...\n")
trend_url <- "https://analytics.das.ohio.gov/t/ODHDPPUB/views/BID-KindergartenImmunizationAssessment/3_TrendMap.csv?:showVizHome=no"
land_url  <- "https://analytics.das.ohio.gov/t/ODHDPPUB/views/BID-KindergartenImmunizationAssessment/0_LandingPage.csv?:showVizHome=no"

raw_trend <- fetch_oh_csv(trend_url)
raw_land  <- fetch_oh_csv(land_url)
vroom::vroom_write(raw_trend, "raw/oh_kg_trend.csv.gz", delim = ",")
vroom::vroom_write(raw_land,  "raw/oh_kg_landing.csv.gz", delim = ",")

yr_col  <- names(raw_trend)[grepl("School Year", names(raw_trend), ignore.case = TRUE)][1]
cov_col <- if ("State Overall Coverage" %in% names(raw_trend)) "State Overall Coverage" else names(raw_trend)[grepl("Coverage", names(raw_trend), ignore.case = TRUE)][1]

kg_trend <- raw_trend %>%
  mutate(
    start_yr = suppressWarnings(as.integer(substr(.data[[yr_col]], 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    geography = "39",
    age = "Kindergarten",
    schoolvax_all_req_rate = scale_pct(.data[[cov_col]])
  ) %>%
  filter(!is.na(start_yr), !is.na(schoolvax_all_req_rate)) %>%
  group_by(geography, time, age) %>%
  summarise(schoolvax_all_req_rate = first(schoolvax_all_req_rate), .groups = "drop")

max_kg_time <- max(kg_trend$time, na.rm = TRUE)
land_clean <- raw_land %>%
  mutate(
    m_nm = str_squish(`Measure Names`),
    val = scale_pct(`Measure Values`),
    col = case_when(
      grepl("^Medical Exemption", m_nm, ignore.case = TRUE)     ~ "schoolvax_total_exempt_med_rate",
      grepl("^Non-Medical Exemption", m_nm, ignore.case = TRUE) ~ "schoolvax_total_exempt_nonmed_rate",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(col), !is.na(val)) %>%
  select(col, val) %>%
  pivot_wider(names_from = col, values_from = val) %>%
  mutate(geography = "39", time = max_kg_time, age = "Kindergarten")

data_school <- kg_trend %>%
  left_join(land_clean, by = c("geography", "time", "age")) %>%
  mutate(
    schoolvax_total_exempt_rate = ifelse(
      !is.na(schoolvax_total_exempt_med_rate) & !is.na(schoolvax_total_exempt_nonmed_rate),
      round(schoolvax_total_exempt_med_rate + schoolvax_total_exempt_nonmed_rate, 2),
      NA_real_
    )
  ) %>%
  arrange(geography, time)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(data_school),
  hash = digest::digest(list(raw_trend, raw_land))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Ohio Kindergarten Immunization Assessment ingestion complete!\n")
