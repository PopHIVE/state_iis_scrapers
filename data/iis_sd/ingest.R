# =============================================================================
# South Dakota Immunization Information System (SDIIS) Data Ingestion
# Source 1: SDIIS Childhood (24-Month: 7-series + MMR, DTaP, Polio, Hib, HepB,
#   Varicella, PCV), Adolescent (13 & 17 yr), and HPV Dashboards (Tableau Public)
#   https://doh.sd.gov/health-data-reports/data-dashboards/childhood-immunization-data-dashboard/
# Source 2: SDIIS Influenza Vaccination Dashboard (Tableau Public)
#   https://public.tableau.com/views/InfluenzaVaccinationDashboard/SDIISAdultTable.csv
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

# Load South Dakota FIPS lookup (State = "46", 66 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
sd_fips <- all_fips %>%
  filter(state == "SD", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

map_sd_county <- function(cnty_vec) {
  c_up <- str_remove_all(toupper(str_squish(as.character(cnty_vec))), "[^A-Z0-9 ]")
  c_up <- str_remove(c_up, "\\s+COUNTY$")
  case_when(
    c_up %in% c("SHANNON", "OGLALA LAKOTA") ~ "OGLALA LAKOTA",
    c_up %in% c("SOUTH DAKOTA", "STATE", "STATEWIDE", "ALL COUNTIES") ~ "STATE_SD",
    TRUE ~ c_up
  )
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

fetch_tab_csv <- function(url) {
  r <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(r)
  readr::read_csv(I(httr::content(r, as = "text", encoding = "UTF-8")),
                  col_types = cols(.default = "c"), show_col_types = FALSE, name_repair = "minimal")
}

# =============================================================================
# PART 1: SDIIS Routine Childhood & Adolescent (Tableau Public CSVs)
# =============================================================================
cat("Fetching South Dakota SDIIS Childhood, Adolescent, and HPV Tableau CSVs...\n")
ch_map_url <- "https://public.tableau.com/views/ChildhoodDashboard2026/MapofVaccines.csv?:showVizHome=no"
raw_ch_map <- fetch_tab_csv(ch_map_url)

# The childhood map has a "Select Vaccine" parameter. With no value it returns
# the combined 7-vaccine series; these values return single antigens.
ch_antigens <- c(
  "MMR" = "iis_mmr_rate", "DTaP" = "iis_dtap_rate", "Polio" = "iis_polio_rate",
  "HIB" = "iis_hib_rate", "Hep B" = "iis_hepb_rate",
  "Varicella" = "iis_varicella_rate", "PCV" = "iis_pcv_rate"
)
raw_ch_antigen <- bind_rows(lapply(names(ch_antigens), function(v) {
  d <- tryCatch(
    fetch_tab_csv(paste0(ch_map_url, "&Select%20Vaccine=", utils::URLencode(v, reserved = TRUE))),
    error = function(e) NULL
  )
  if (is.null(d)) {
    warning("SD childhood map: no data for Select Vaccine = ", v)
    return(NULL)
  }
  d <- d[, !duplicated(names(d))]
  d$select_vaccine <- v
  d
}))
vroom::vroom_write(raw_ch_antigen, "raw/sd_childhood_map_antigens.csv.gz", delim = ",")
raw_13_map <- fetch_tab_csv("https://public.tableau.com/views/13and17YearOldDashboard/13yrVaccineCountyMap.csv?:showVizHome=no")
raw_17_map <- fetch_tab_csv("https://public.tableau.com/views/13and17YearOldDashboard/17yrVaccineCountyMap.csv?:showVizHome=no")
raw_hpv_yr <- fetch_tab_csv("https://public.tableau.com/views/2026HPVDashboard/YearlyComparison.csv?:showVizHome=no")

vroom::vroom_write(raw_ch_map[, !duplicated(names(raw_ch_map))], "raw/sd_childhood_map.csv.gz", delim = ",")
vroom::vroom_write(raw_13_map, "raw/sd_13yr_map.csv.gz", delim = ",")
vroom::vroom_write(raw_17_map, "raw/sd_17yr_map.csv.gz", delim = ",")
vroom::vroom_write(raw_hpv_yr, "raw/sd_hpv_yearly.csv.gz", delim = ",")

# 1a. HPV Yearly Comparison (2022-2025 across all 66 Counties + South Dakota)
hpv_long <- raw_hpv_yr %>%
  mutate(
    cnty_lookup = map_sd_county(`Geographic Area`),
    yr = suppressWarnings(as.integer(str_extract(`Measure Names`, "20[0-9]{2}"))),
    time = sprintf("%04d-01-01", yr),
    val = scale_pct(`Measure Values`)
  ) %>%
  left_join(sd_fips, by = c("cnty_lookup" = "county_clean")) %>%
  mutate(geography = ifelse(cnty_lookup == "STATE_SD", "46", geography)) %>%
  filter(!is.na(geography), !is.na(yr), !is.na(val)) %>%
  transmute(geography, time, age = "13-17 Years", col = "iis_hpv_rate", val)

max_adol_date <- max(hpv_long$time, na.rm = TRUE)

# 1b. Childhood 24-month 7-series county map (excluding non-county "All Counties" summary row)
ch_co_long <- raw_ch_map[, !duplicated(names(raw_ch_map))] %>%
  filter(
    !grepl("All Counties", `County 1 lowercase`, ignore.case = TRUE),
    !toupper(str_squish(County)) %in% c("SOUTH DAKOTA", "ALL COUNTIES", "STATE", "STATEWIDE")
  ) %>%
  mutate(
    cnty_lookup = map_sd_county(County),
    val = scale_pct(`Select Vaccine Percent`)
  ) %>%
  left_join(sd_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(val), val <= 100) %>%
  transmute(geography, time = max_adol_date, age = "24 Months", col = "iis_7series_rate", val)

# 1c. Childhood 24-month single-antigen county maps (same filters as 1b; the
#     "All Counties" row is a non-percentage aggregate and is excluded)
ch_ag_long <- raw_ch_antigen %>%
  filter(
    !grepl("All Counties", `County 1 lowercase`, ignore.case = TRUE),
    !toupper(str_squish(County)) %in% c("SOUTH DAKOTA", "ALL COUNTIES", "STATE", "STATEWIDE")
  ) %>%
  mutate(
    cnty_lookup = map_sd_county(County),
    val = suppressWarnings(as.numeric(gsub("[,%\\s]", "", `Select Vaccine Percent`))),
    col = unname(ch_antigens[select_vaccine])
  ) %>%
  left_join(sd_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(val), val <= 100) %>%
  transmute(geography, time = max_adol_date, age = "24 Months", col, val)

adol13_long <- raw_13_map %>%
  mutate(
    cnty_lookup = map_sd_county(`Lower Case County`),
    val = scale_pct(`Measure Values`)
  ) %>%
  left_join(sd_fips, by = c("cnty_lookup" = "county_clean")) %>%
  mutate(geography = ifelse(cnty_lookup == "STATE_SD", "46", geography)) %>%
  filter(!is.na(geography), !is.na(val)) %>%
  transmute(geography, time = max_adol_date, age = "13 Years", col = "iis_hpv_rate", val)

adol17_long <- raw_17_map %>%
  mutate(
    cnty_lookup = map_sd_county(`Lower Case County`),
    val = scale_pct(`Measure Values`)
  ) %>%
  left_join(sd_fips, by = c("cnty_lookup" = "county_clean")) %>%
  mutate(geography = ifelse(cnty_lookup == "STATE_SD", "46", geography)) %>%
  filter(!is.na(geography), !is.na(val)) %>%
  transmute(geography, time = max_adol_date, age = "17 Years", col = "iis_menb_rate", val)

data_routine <- bind_rows(ch_co_long, ch_ag_long, hpv_long, adol13_long, adol17_long) %>%
  group_by(geography, time, age, col) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: SDIIS Seasonal Influenza Vaccination Coverage (66 Counties + State)
# =============================================================================
cat("Fetching South Dakota SDIIS Influenza Vaccination CSV...\n")
raw_flu <- fetch_tab_csv("https://public.tableau.com/views/InfluenzaVaccinationDashboard/SDIISAdultTable.csv?:showVizHome=no")
vroom::vroom_write(raw_flu, "raw/sd_flu_county.csv.gz", delim = ",")

flu_date <- format(Sys.Date(), "%Y-%m-01")
flu_co <- raw_flu %>%
  mutate(
    cnty_lookup = map_sd_county(County),
    iis_flu_rate = scale_pct(Percentage)
  ) %>%
  left_join(sd_fips, by = c("cnty_lookup" = "county_clean")) %>%
  mutate(geography = ifelse(cnty_lookup == "STATE_SD", "46", geography)) %>%
  filter(!is.na(geography), !is.na(iis_flu_rate)) %>%
  group_by(geography) %>%
  summarise(iis_flu_rate = round(mean(iis_flu_rate, na.rm = TRUE), 2), .groups = "drop") %>%
  mutate(time = flu_date)

if (!("46" %in% flu_co$geography)) {
  flu_co <- bind_rows(
    flu_co,
    tibble(geography = "46", time = flu_date, iis_flu_rate = round(mean(flu_co$iis_flu_rate, na.rm = TRUE), 2))
  )
}

data_resp <- flu_co %>%
  relocate(geography, time) %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(data_routine, data_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("South Dakota SDIIS ingestion complete!\n")
