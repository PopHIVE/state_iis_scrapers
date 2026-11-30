# =============================================================================
# Maryland ImmuNet COVID-19 Immunization Data Ingestion
# Source: Maryland Open Data (Socrata opendata.maryland.gov — ImmuNet COVID-19)
#   County Vaccinations: https://opendata.maryland.gov/resource/4ibg-xizv.csv
#   Statewide Totals:    https://opendata.maryland.gov/resource/6j26-vi5v.csv
# Note: MDH Center for Immunization Annual Kindergarten Vaccine Coverage Survey
#   data have been separated into schoolvax/schoolvax_md.
# =============================================================================

library(dplyr)
library(httr)
library(readr)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Maryland FIPS lookup (State = "24", 23 counties + Baltimore city = 24)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
md_fips <- all_fips %>%
  filter(state == "MD", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_replace("\\s+CITY$", " CITY") %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

map_md_geo <- function(x) {
  c_up <- str_remove_all(toupper(str_squish(as.character(x))), "[^A-Z0-9 ]")
  case_when(
    c_up %in% c("STATE OF MARYLAND", "MARYLAND", "STATEWIDE", "TOTAL") ~ "STATE_MD",
    c_up %in% c("BALTIMORE CITY", "CITY OF BALTIMORE") ~ "BALTIMORE CITY",
    c_up %in% c("BALTIMORE COUNTY", "BALTIMORE") ~ "BALTIMORE",
    c_up %in% c("ST MARYS", "ST MARYS COUNTY", "SAINT MARYS", "SAINT MARYS COUNTY") ~ "ST MARYS",
    c_up %in% c("PRINCE GEORGES", "PRINCE GEORGES COUNTY") ~ "PRINCE GEORGES",
    c_up %in% c("QUEEN ANNES", "QUEEN ANNES COUNTY") ~ "QUEEN ANNES",
    TRUE ~ str_remove(c_up, "\\s+COUNTY$")
  )
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Fetching Maryland ImmuNet COVID-19 County & Statewide datasets from opendata.maryland.gov...\n")
r_co <- httr::GET("https://opendata.maryland.gov/resource/4ibg-xizv.csv?$limit=50000",
                  httr_cfg, httr::user_agent(ua_str), httr::timeout(90))
httr::stop_for_status(r_co)
raw_co <- readr::read_csv(I(httr::content(r_co, as = "text", encoding = "UTF-8")),
                          col_types = cols(.default = "c"), show_col_types = FALSE)

r_st <- httr::GET("https://opendata.maryland.gov/resource/6j26-vi5v.csv?$limit=50000",
                  httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
httr::stop_for_status(r_st)
raw_st <- readr::read_csv(I(httr::content(r_st, as = "text", encoding = "UTF-8")),
                          col_types = cols(.default = "c"), show_col_types = FALSE)

vroom::vroom_write(raw_co, "raw/md_covid_county_4ibg_xizv.csv.gz", delim = ",")
vroom::vroom_write(raw_st, "raw/md_covid_state_6j26_vi5v.csv.gz", delim = ",")

co_monthly <- raw_co %>%
  mutate(
    dt = substr(vaccination_date, 1, 10),
    ym = substr(dt, 1, 7),
    cnty_lookup = map_md_geo(county),
    full_vax = suppressWarnings(as.numeric(fullyvaccinatedcumulative))
  ) %>%
  filter(grepl("^202[0-9]-[0-9]{2}-[0-9]{2}$", dt)) %>%
  left_join(md_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(full_vax)) %>%
  group_by(geography, ym) %>%
  slice_max(order_by = dt, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(geography, time = dt, iis_covid_count = full_vax)

st_monthly <- raw_st %>%
  mutate(
    dt = substr(vaccination_date, 1, 10),
    ym = substr(dt, 1, 7),
    tot_doses = suppressWarnings(as.numeric(combinedtotalcumulative))
  ) %>%
  filter(grepl("^202[0-9]-[0-9]{2}-[0-9]{2}$", dt), !is.na(tot_doses)) %>%
  group_by(ym) %>%
  slice_max(order_by = dt, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(geography = "24", time = dt, iis_covid_count = tot_doses)

data_resp <- bind_rows(co_monthly, st_monthly) %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(raw_co, raw_st))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Maryland ImmuNet COVID-19 ingestion complete!\n")
