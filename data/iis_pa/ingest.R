# =============================================================================
# Pennsylvania Statewide Immunization Information System (PA-SIIS) Ingestion
# Source: Open Data PA (Socrata data.pa.gov — PA-SIIS COVID-19 Vaccinations by County)
#   https://data.pa.gov/resource/gcnb-epac.csv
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

# Load Pennsylvania FIPS lookup (State = "42", 67 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
pa_fips <- all_fips %>%
  filter(state == "PA", nchar(geography) == 5) %>%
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

cat("Fetching Pennsylvania PA-SIIS COVID-19 County Coverage from data.pa.gov...\n")
r_pa_cov <- httr::GET("https://data.pa.gov/resource/gcnb-epac.csv?$limit=5000",
                      httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
httr::stop_for_status(r_pa_cov)
raw_pa_cov <- readr::read_csv(I(httr::content(r_pa_cov, as = "text", encoding = "UTF-8")),
                              col_types = cols(.default = "c"), show_col_types = FALSE)
vroom::vroom_write(raw_pa_cov, "raw/pa_covid_county_gcnb_epac.csv.gz", delim = ",")

# Also get latest date from bicw-3gwi
r_dt <- tryCatch(httr::GET("https://data.pa.gov/resource/bicw-3gwi.csv?$select=max(date)",
                           httr_cfg, httr::user_agent(ua_str), httr::timeout(20)), error = function(e) NULL)
max_cov_dt <- if (!is.null(r_dt) && httr::status_code(r_dt) == 200) {
  str_extract(httr::content(r_dt, as = "text", encoding = "UTF-8"), "202[0-9]-[0-9]{2}-[0-9]{2}")
} else NA_character_
if (is.na(max_cov_dt)) max_cov_dt <- "2024-05-01"

cov_co <- raw_pa_cov %>%
  mutate(
    cnty_clean = str_remove_all(toupper(str_squish(county)), "[^A-Z0-9 ]"),
    cnty_clean = str_remove(cnty_clean, "\\s+COUNTY$"),
    cnty_clean = ifelse(cnty_clean == "MC KEAN", "MCKEAN", cnty_clean),
    pop = suppressWarnings(as.numeric(county_population)),
    biv = suppressWarnings(as.numeric(bivalent_booster_1)),
    ful = suppressWarnings(as.numeric(fully_covered))
  ) %>%
  left_join(pa_fips, by = c("cnty_clean" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(pop), pop > 0) %>%
  transmute(
    geography,
    time = max_cov_dt,
    iis_covid_count = ful,
    iis_covid_pop = pop,
    iis_covid_rate = round(ful / pop * 100, 2)
  )

cov_st <- tibble(
  geography = "42",
  time = max_cov_dt,
  iis_covid_count = sum(cov_co$iis_covid_count, na.rm = TRUE),
  iis_covid_pop = sum(cov_co$iis_covid_pop, na.rm = TRUE),
  iis_covid_rate = round(sum(cov_co$iis_covid_count, na.rm = TRUE) / sum(cov_co$iis_covid_pop, na.rm = TRUE) * 100, 2)
)

data_resp <- bind_rows(cov_co, cov_st) %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(data_resp)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Pennsylvania PA-SIIS ingestion complete!\n")
