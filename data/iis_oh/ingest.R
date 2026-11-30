# =============================================================================
# Ohio ImpactSIIS COVID-19 Immunization Data Ingestion
# Source: ODH COVID-19 Reporting (ImpactSIIS Latest Seasonal Vaccine by County)
#   https://analytics.das.ohio.gov/t/ODHDPPUB/views/COVID-19Reporting_16844214612000/VaccineGeographic-Tabular.csv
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

# Load Ohio FIPS lookup (State = "39", 88 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
oh_fips <- all_fips %>%
  filter(state == "OH", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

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

cat("Fetching Ohio ImpactSIIS County COVID-19 vaccination table...\n")
covid_url <- "https://analytics.das.ohio.gov/t/ODHDPPUB/views/COVID-19Reporting_16844214612000/VaccineGeographic-Tabular.csv?:showVizHome=no"
raw_covid <- fetch_oh_csv(covid_url)
vroom::vroom_write(raw_covid, "raw/oh_covid_county.csv.gz", delim = ",")

snap_date <- format(Sys.Date(), "%Y-%m-01")

covid_co <- raw_covid %>%
  mutate(
    county_clean = str_remove_all(toupper(str_squish(County)), "[^A-Z0-9 ]"),
    county_clean = str_remove(county_clean, "\\s+COUNTY$"),
    iis_covid_pop = parse_num(`County Population`),
    iis_covid_rate = scale_pct(`latest vacc %`),
    iis_covid_count = parse_num(`Individuals with Latest Vaccine`)
  ) %>%
  left_join(oh_fips, by = "county_clean") %>%
  filter(!is.na(geography)) %>%
  transmute(geography, time = snap_date, iis_covid_rate, iis_covid_count, iis_covid_pop)

covid_st <- tibble(
  geography = "39",
  time = snap_date,
  iis_covid_count = sum(covid_co$iis_covid_count, na.rm = TRUE),
  iis_covid_pop = sum(covid_co$iis_covid_pop, na.rm = TRUE),
  iis_covid_rate = round(sum(covid_co$iis_covid_count, na.rm = TRUE) / sum(covid_co$iis_covid_pop, na.rm = TRUE) * 100, 2)
)

data_resp <- bind_rows(covid_co, covid_st) %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(raw_covid)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Ohio ImpactSIIS ingestion complete!\n")
