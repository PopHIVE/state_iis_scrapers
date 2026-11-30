# =============================================================================
# Delaware DelVAX Respiratory Immunization Data Ingestion
# Source: Delaware Open Data (Socrata data.delaware.gov — My Healthy Community / DelVAX)
#   Influenza Vaccinations (County & State): https://data.delaware.gov/resource/db7v-avfm.csv
#   COVID-19 Vaccinations (County & State):  https://data.delaware.gov/resource/pj9y-zapu.csv
#   Weekly Flu/COVID/RSV Doses (Statewide):  https://data.delaware.gov/resource/qdtp-irfz.csv
# Note: Delaware DPH Kindergarten Immunization Survey PDF data have been
#   separated into schoolvax/schoolvax_de.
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

# Delaware FIPS: State = "10", Kent = "10001", New Castle = "10003", Sussex = "10005"
map_de_geo <- function(loc) {
  l_up <- toupper(str_squish(as.character(loc)))
  case_when(
    l_up %in% c("DELAWARE", "STATEWIDE", "STATE OF DELAWARE") ~ "10",
    l_up == "KENT COUNTY"       ~ "10001",
    l_up == "NEW CASTLE COUNTY" ~ "10003",
    l_up == "SUSSEX COUNTY"     ~ "10005",
    TRUE ~ NA_character_
  )
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_soc_csv <- function(base_url, query_params = list()) {
  r <- httr::GET(base_url, query = query_params, httr_cfg, httr::user_agent(ua_str), httr::timeout(90))
  httr::stop_for_status(r)
  readr::read_csv(I(httr::content(r, as = "text", encoding = "UTF-8")),
                  col_types = cols(.default = "c"), show_col_types = FALSE)
}

cat("Fetching Delaware DelVAX Flu, COVID-19, and Weekly Respiratory datasets...\n")
raw_flu <- fetch_soc_csv(
  "https://data.delaware.gov/resource/db7v-avfm.csv",
  list(`$where` = "location in('Delaware','Kent County','New Castle County','Sussex County') AND age_adjusted=false",
       `$limit` = "50000")
)
raw_cov <- fetch_soc_csv(
  "https://data.delaware.gov/resource/pj9y-zapu.csv",
  list(`$where` = "location in('Delaware','Kent County','New Castle County','Sussex County') AND indicator in('Doses of Updated COVID-19 Vaccine Administered (This Season)','Percentage Vaccinated With an Updated Dose (This Season)','Doses of Updated 2023-2024 COVID-19 Vaccine Administered','Percentage Vaccinated with an Updated 2023-2024 Dose')",
       `$limit` = "50000")
)
raw_wk <- fetch_soc_csv("https://data.delaware.gov/resource/qdtp-irfz.csv", list(`$limit` = "5000"))

vroom::vroom_write(raw_flu, "raw/de_flu_db7v_avfm.csv.gz", delim = ",")
vroom::vroom_write(raw_cov, "raw/de_covid_pj9y_zapu.csv.gz", delim = ",")
vroom::vroom_write(raw_wk,  "raw/de_weekly_resp_qdtp_irfz.csv.gz", delim = ",")

flu_long <- raw_flu %>%
  mutate(
    geography = map_de_geo(location),
    time = substr(end_date, 1, 10),
    age_m = str_match(indicator, "Age:\\s*([^\\)]+)\\)")[, 2],
    has_other_strat = grepl("Race:|Ethnicity:|Sex:", indicator, ignore.case = TRUE),
    age = ifelse(is.na(age_m), "All", str_squish(age_m)),
    val = suppressWarnings(as.numeric(value)),
    col = case_when(
      grepl("^Percentage Vaccinated", indicator) ~ "iis_flu_rate",
      grepl("^Flu Vaccine Doses Administered", indicator) ~ "iis_flu_count",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!has_other_strat, !is.na(geography), grepl("^20[0-9]{2}-[0-9]{2}-[0-9]{2}$", time), !is.na(col), !is.na(val)) %>%
  transmute(geography, time, age, col, val = round(val, 2))

cov_long <- raw_cov %>%
  mutate(
    geography = map_de_geo(location),
    time = substr(end_date, 1, 10),
    age = "All",
    val = suppressWarnings(as.numeric(value)),
    col = case_when(
      grepl("^Percentage Vaccinated", indicator, ignore.case = TRUE) ~ "iis_covid_rate",
      grepl("^Doses of Updated", indicator, ignore.case = TRUE)      ~ "iis_covid_count",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(geography), grepl("^20[0-9]{2}-[0-9]{2}-[0-9]{2}$", time), !is.na(col), !is.na(val)) %>%
  transmute(geography, time, age, col, val = round(val, 2))

wk_long <- raw_wk %>%
  mutate(
    geography = map_de_geo(geography),
    time = substr(week_end_date, 1, 10),
    age = "All",
    iis_flu_count   = suppressWarnings(as.numeric(flu_doses_administered)),
    iis_covid_count = suppressWarnings(as.numeric(covid_doses_administered)),
    iis_rsv_count   = suppressWarnings(as.numeric(rsv_doses_administered))
  ) %>%
  filter(!is.na(geography), grepl("^20[0-9]{2}-[0-9]{2}-[0-9]{2}$", time)) %>%
  select(geography, time, age, iis_flu_count, iis_covid_count, iis_rsv_count) %>%
  pivot_longer(cols = starts_with("iis_"), names_to = "col", values_to = "val") %>%
  filter(!is.na(val))

data_resp <- bind_rows(flu_long, cov_long, wk_long) %>%
  group_by(geography, time, age, col) %>%
  summarise(val = max(val, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(raw_flu, raw_cov, raw_wk))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Delaware DelVAX respiratory ingestion complete!\n")
