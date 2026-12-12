# =============================================================================
# Florida SHOTS / FLHealthCHARTS Immunization Data Ingestion
# Source 1 (Full-Population Florida SHOTS):
#   cid=0899 (Adolescent HPV, Ages 9-17 across all 67 counties + statewide):
#   https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=HPV.TenYrsRpt&cid=0899
# Source 2 (Stratified Random Birth-Cohort Sample Evaluated via Florida SHOTS):
#   cid=81 (Children Aged 2 Years Basic Series across FL's 24 largest counties + statewide):
#   https://www.flhealthcharts.gov/ChartsReports/rdPage.aspx?rdReport=NonVitalIndRateOnly.TenYrsRpt&cid=81
#   METHODOLOGY FLAG: FL DOH cid=81 evaluates a stratified random birth-cohort
#   sample across Florida's 24 largest counties and statewide using Florida SHOTS
#   immunization records (sampling_methodology_flag = stratified_random_sample_evaluated_via_florida_shots).
# Source 3 (same 2-year-old survey, statewide by vaccine dose, 2001-2020):
#   "Results of the Survey of Immunization Levels in 2-Year-Old Children (2020)",
#   Table 3, archived copy committed as raw/fl_2yo_survey_2020.pdf
#   (https://web.archive.org/web/20220319202321/https://www.floridahealth.gov/programs-and-services/immunization/resources/surveys/_documents/2yo2020.pdf)
#   Same METHODOLOGY FLAG as cid=81. FL DOH has not posted a later edition.
# Note: FL DOH Annual Kindergarten Immunization Survey (cid=75) has been
#   separated into schoolvax/schoolvax_fl.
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

fetch_fl_tenyr_csv <- function(html_url, raw_gz_path, html_gz_path = NULL) {
  # 1. Fetch HTML to get exact 4-digit column years from dtTenYrsDataGrid header
  rh <- httr::GET(html_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(90))
  httr::stop_for_status(rh)
  html_txt <- httr::content(rh, as = "text", encoding = "UTF-8")
  if (!is.null(html_gz_path)) {
    con_h <- gzfile(html_gz_path, "wt", encoding = "UTF-8")
    writeLines(html_txt, con_h)
    close(con_h)
  }
  doc <- xml2::read_html(html_txt)
  ths <- str_squish(xml2::xml_text(xml2::xml_find_all(doc, "//table[@id='dtTenYrsDataGrid']//th | //table[contains(@id,'TenYrs')]//th")))
  yrs <- unique(na.omit(str_extract(ths, "^20[0-9]{2}$")))
  if (length(yrs) == 0) {
    yrs <- unique(na.omit(str_extract(str_squish(xml2::xml_text(xml2::xml_find_all(doc, "//th | //td"))), "^20[0-9]{2}$")))
  }

  # 2. Fetch full unpaginated 68-row CSV via rdReportFormat=CSV&rdExportTableID=dtTenYrsDataGrid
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

# =============================================================================
# 1. Children Aged 2 Years Fully Immunized (cid=81: Stratified Random Sample via Florida SHOTS)
# =============================================================================
cat("Fetching FLHealthCHARTS 2-Year-Old Basic Series CSV (cid=81)...\n")
res_2yr <- fetch_fl_tenyr_csv(
  "https://www.flhealthcharts.gov/ChartsReports/rdPage.aspx?rdReport=NonVitalIndRateOnly.TenYrsRpt&cid=81",
  "raw/fl_cid81_2yr.csv.gz",
  "raw/fl_cid81_2yr.html.gz"
)
df_2yr_raw <- res_2yr$df
n_yr_2 <- min(length(res_2yr$years), ncol(df_2yr_raw) - 1L)
yrs_2 <- res_2yr$years[seq_len(n_yr_2)]

long_2yr <- lapply(seq_len(n_yr_2), function(k) {
  tibble(
    County = as.character(df_2yr_raw[[1]]),
    time = sprintf("%s-01-01", yrs_2[k]),
    age = "24 Months",
    iis_7series_rate = parse_num(df_2yr_raw[[k + 1L]])
  )
})
df_2yr <- bind_rows(long_2yr) %>%
  mutate(jur = map_fl_geo(County)) %>%
  left_join(fl_fips, by = c("jur" = "county_clean")) %>%
  mutate(geography = ifelse(jur == "STATE_FL", "12", geography)) %>%
  filter(!is.na(geography), !is.na(iis_7series_rate)) %>%
  select(geography, time, age, iis_7series_rate)

# =============================================================================
# 2. Adolescent HPV Vaccination (cid=0899: Full-Population Florida SHOTS, 67 Counties + State)
# =============================================================================
cat("Fetching FLHealthCHARTS Adolescent HPV Ten-Year CSV (cid=0899)...\n")
res_hpv <- fetch_fl_tenyr_csv(
  "https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=HPV.TenYrsRpt&cid=0899",
  "raw/fl_cid0899_hpv.csv.gz"
)
df_hpv_raw <- res_hpv$df
n_yr_h <- min(length(res_hpv$years), floor((ncol(df_hpv_raw) - 1L) / 3L))
yrs_h <- res_hpv$years[seq_len(n_yr_h)]

long_hpv <- lapply(seq_len(n_yr_h), function(k) {
  base_c <- 1L + (k - 1L) * 3L
  tibble(
    County = as.character(df_hpv_raw[[1]]),
    time = sprintf("%s-01-01", yrs_h[k]),
    age = "9-17 Years",
    iis_hpv_count = parse_num(df_hpv_raw[[base_c + 1L]]),
    iis_pop       = parse_num(df_hpv_raw[[base_c + 2L]]),
    iis_hpv_rate  = parse_num(df_hpv_raw[[base_c + 3L]])
  )
})
df_hpv <- bind_rows(long_hpv) %>%
  mutate(jur = map_fl_geo(County)) %>%
  left_join(fl_fips, by = c("jur" = "county_clean")) %>%
  mutate(geography = ifelse(jur == "STATE_FL", "12", geography)) %>%
  filter(!is.na(geography), !is.na(iis_hpv_rate)) %>%
  select(geography, time, age, iis_pop, iis_hpv_count, iis_hpv_rate)

data_routine <- full_join(df_2yr, df_hpv, by = c("geography", "time", "age")) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  hash = digest::digest(data_routine)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
# =============================================================================
# 3. 2-Year-Old Survey Report 2020, Table 3: statewide coverage by vaccine dose
# =============================================================================
# Statewide coverage by age 24 months for each vaccine in the series (incl.
# >=1 MMR), survey years 2001-2020, from the stratified random sample evaluated
# via Florida SHOTS (sampling_methodology_flag =
# stratified_random_sample_evaluated_via_florida_shots). 2009 has no
# per-vaccine values (N/A in the report) and is dropped.
survey_pdf <- "raw/fl_2yo_survey_2020.pdf"
survey_raw_state <- unname(tools::md5sum(survey_pdf))
if (!identical(process$survey_raw_state, survey_raw_state)) {
  pg <- pdftools::pdf_text(survey_pdf)
  pg <- pg[grepl("Table 3\\. Vaccination coverage by specified vaccine series", pg)][1]
  t3 <- str_match(strsplit(pg, "\n")[[1]],
                  "^\\s*(20[0-2][0-9])[0-9,]*\\s+([0-9,]+)\\s+(4:3:1[0-9:]*)\\s+(.+)$")
  t3 <- t3[!is.na(t3[, 1]), , drop = FALSE]
  vals <- strsplit(str_squish(t3[, 5]), " ")
  if (!length(vals) || any(lengths(vals) != 14)) stop("FL 2-year-old survey Table 3 layout changed")
  num <- function(i) suppressWarnings(as.numeric(vapply(vals, `[`, "", i)))  # "N/A" -> NA
  data_survey <- tibble(
    geography = "12",
    time = paste0(t3[, 2], "-12-31"),
    age = "24 Months",
    survey_participants = as.numeric(gsub(",", "", t3[, 3])),
    iis_dtap_rate = num(4),
    iis_polio_rate = num(5),
    iis_mmr_rate = num(6),
    iis_hib_rate = num(7),
    iis_hepb_rate = num(8),
    iis_varicella_rate = num(9),
    iis_pcv_rate = num(10)
  ) %>%
    filter(if_any(starts_with("iis_"), ~ !is.na(.x))) %>%  # drops 2009 (N/A)
    arrange(time)
  if (nrow(data_survey) < 19) warning("FL 2-year-old survey Table 3: only ", nrow(data_survey), " years parsed")
  vroom::vroom_write(data_survey, "standard/data_childhood_survey.csv.gz", delim = ",")
  cat("  Saved standard/data_childhood_survey.csv.gz:", nrow(data_survey), "rows x", ncol(data_survey), "cols\n")
  process$survey_raw_state <- survey_raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Florida SHOTS / FLHealthCHARTS routine ingestion complete!\n")
