# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_fl -> schoolvax/schoolvax_fl)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Florida Department of Health (FL DOH) Kindergarten Immunization Survey (FLHealthCHARTS cid=75) of enrolled public and private kindergarten students across all 67 Florida counties, distinct from population-level Florida SHOTS IIS surveillance.
# =============================================================================
# Florida DOH Annual Kindergarten Immunization Survey Ingestion (FLHealthCHARTS cid=75)
# Source: Florida Department of Health FLHealthCHARTS Ten-Year County Report
#   cid=75 (Kindergarten Coverage):
#   https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=NonVitalIndNoGrp.TenYrsRpt&cid=75
# =============================================================================

library(dplyr)
library(httr)
library(readr)
library(xml2)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Florida FIPS lookup (State = "12", 67 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
fl_fips <- all_fips %>%
  filter(state == "FL", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

map_fl_geo <- function(x) {
  c_up <- str_remove_all(toupper(str_squish(as.character(x))), "[^A-Z0-9 ]")
  c_up <- str_remove(c_up, "\\s+COUNTY$")
  case_when(
    c_up %in% c("FLORIDA", "STATE", "STATEWIDE", "TOTAL") ~ "STATE_FL",
    c_up %in% c("DADE", "MIAMI DADE", "MIAMIDADE") ~ "MIAMI DADE",
    c_up %in% c("DE SOTO", "DESOTO")               ~ "DESOTO",
    c_up %in% c("ST JOHNS", "SAINT JOHNS")         ~ "ST JOHNS",
    c_up %in% c("ST LUCIE", "SAINT LUCIE")         ~ "ST LUCIE",
    TRUE ~ c_up
  )
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_fl_tenyr_csv <- function(html_url, raw_gz_path) {
  rh <- httr::GET(html_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(90))
  httr::stop_for_status(rh)
  html_txt <- httr::content(rh, as = "text", encoding = "UTF-8")
  doc <- xml2::read_html(html_txt)
  ths <- str_squish(xml2::xml_text(xml2::xml_find_all(doc, "//table[@id='dtTenYrsDataGrid']//th | //table[contains(@id,'TenYrs')]//th")))
  yrs <- unique(na.omit(str_extract(ths, "^20[0-9]{2}$")))
  if (length(yrs) == 0) {
    yrs <- unique(na.omit(str_extract(str_squish(xml2::xml_text(xml2::xml_find_all(doc, "//th | //td"))), "^20[0-9]{2}$")))
  }

  csv_url <- paste0(html_url, "&rdReportFormat=CSV&rdExportTableID=dtTenYrsDataGrid")
  rc <- httr::GET(csv_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(90))
  httr::stop_for_status(rc)
  csv_txt <- httr::content(rc, as = "text", encoding = "UTF-8")
  csv_txt <- sub("^\ufeff", "", csv_txt)

  df_raw <- readr::read_csv(I(csv_txt), col_types = cols(.default = "c"), show_col_types = FALSE, name_repair = "minimal")
  df_save <- df_raw
  names(df_save) <- make.unique(names(df_save))
  vroom::vroom_write(df_save, raw_gz_path, delim = ",")
  list(df = df_raw, years = yrs)
}

parse_num <- function(x) suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))

cat("Fetching FLHealthCHARTS Kindergarten Immunization Levels CSV (cid=75)...\n")
res_kg <- fetch_fl_tenyr_csv(
  "https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=NonVitalIndNoGrp.TenYrsRpt&cid=75",
  "raw/fl_cid75_kg.csv.gz"
)
df_kg_raw <- res_kg$df
n_yr_k <- min(length(res_kg$years), floor((ncol(df_kg_raw) - 1L) / 2L))
yrs_k <- res_kg$years[seq_len(n_yr_k)]

long_kg <- lapply(seq_len(n_yr_k), function(k) {
  base_c <- 1L + (k - 1L) * 2L
  tibble(
    County = as.character(df_kg_raw[[1]]),
    time = sprintf("%04d-09-01", as.integer(yrs_k[k]) - 1L),
    age = "Kindergarten",
    schoolvax_all_req_count = parse_num(df_kg_raw[[base_c + 1L]]),
    schoolvax_all_req_rate  = parse_num(df_kg_raw[[base_c + 2L]])
  )
})
data_school <- bind_rows(long_kg) %>%
  mutate(jur = map_fl_geo(County)) %>%
  left_join(fl_fips, by = c("jur" = "county_clean")) %>%
  mutate(geography = ifelse(jur == "STATE_FL", "12", geography)) %>%
  filter(!is.na(geography), !is.na(schoolvax_all_req_rate)) %>%
  select(geography, time, age, schoolvax_all_req_count, schoolvax_all_req_rate) %>%
  arrange(geography, time)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(data_school),
  hash = digest::digest(data_school)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Florida DOH Kindergarten Immunization Survey ingestion complete!\n")
