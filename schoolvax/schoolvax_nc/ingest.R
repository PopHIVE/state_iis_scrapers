# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_nc -> schoolvax/schoolvax_nc)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported North Carolina Kindergarten Immunization Compliance Survey across all 100 counties, distinct from population-level NCIR registry surveillance.
# =============================================================================
# North Carolina Annual Kindergarten Immunization Compliance Survey Ingestion
# Source: NCDHHS Kindergarten Immunization Dashboard (Tableau Server)
#   https://bidashboards.nc.gov/t/DHHS-DPH/views/newsizeSchoolImmunizationComplianceDashboardaccessibleversion/CountyDownload.csv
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

# Load North Carolina FIPS lookup (State = "37", 100 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nc_fips <- all_fips %>%
  filter(state == "NC", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Fetching North Carolina Kindergarten Immunization CSVs from bidashboards.nc.gov...\n")
nc_tab_base <- "https://bidashboards.nc.gov/t/DHHS-DPH/views/newsizeSchoolImmunizationComplianceDashboardaccessibleversion/"

cur_yr <- as.integer(format(Sys.Date(), "%Y"))
sy_candidates <- c(
  sprintf("%d-%02d", 2018:cur_yr, (2019:(cur_yr + 1L)) %% 100),
  sprintf("%d-%d",   2018:cur_yr, 2019:(cur_yr + 1L))
)

k_dfs <- list()
seen_hashes <- character()
for (sy in sy_candidates) {
  r_k <- tryCatch(
    httr::GET(
      paste0(nc_tab_base, "CountyDownload.csv"),
      query = list(":embed" = "y", ":showVizHome" = "no", "Academic Year" = sy),
      httr_cfg,
      httr::user_agent(ua_str),
      httr::timeout(30)
    ),
    error = function(e) NULL
  )
  if (is.null(r_k) || httr::status_code(r_k) != 200) next
  txt_k <- httr::content(r_k, as = "text", encoding = "UTF-8")
  if (nchar(str_trim(txt_k)) < 100 || !grepl("County", txt_k)) next
  h_k <- digest::digest(txt_k)
  if (h_k %in% seen_hashes) next
  seen_hashes <- c(seen_hashes, h_k)
  df_k <- suppressMessages(readr::read_csv(I(txt_k), col_types = readr::cols(.default = "c"), show_col_types = FALSE))
  if (nrow(df_k) > 0) {
    df_k$school_year_q <- sy
    k_dfs[[length(k_dfs) + 1L]] <- df_k
  }
}

if (length(k_dfs) == 0) {
  r_k0 <- httr::GET(paste0(nc_tab_base, "CountyDownload.csv?:embed=y&:showVizHome=no"), httr_cfg, httr::user_agent(ua_str), httr::timeout(30))
  txt_k0 <- httr::content(r_k0, as = "text", encoding = "UTF-8")
  df_k0 <- suppressMessages(readr::read_csv(I(txt_k0), col_types = readr::cols(.default = "c"), show_col_types = FALSE))
  df_k0$school_year_q <- sprintf("%d-%02d", cur_yr - 2L, (cur_yr - 1L) %% 100)
  k_dfs[[1]] <- df_k0
}

raw_k <- bind_rows(k_dfs)
vroom::vroom_write(raw_k, "raw/nc_kindergarten_county.csv.gz", delim = ",")

k_measure_map <- c(
  "Total Enrollment"               = "enrollment",
  "Up to Date (Count)"             = "schoolvax_all_req_count",
  "Up to Date (%)"                 = "schoolvax_all_req_rate",
  "Provisionally Enrolled (Count)" = "schoolvax_provisional_count",
  "Provisionally Enrolled (%)"     = "schoolvax_provisional_rate",
  "Not Up to Date (Count)"         = "schoolvax_noncompliant_count",
  "Not Up to Date (%)"             = "schoolvax_noncompliant_rate",
  "Medical Exemption (Count)"      = "schoolvax_total_exempt_med_count",
  "Medical Exemption (%)"          = "schoolvax_total_exempt_med_rate",
  "Religious Exemption (Count)"    = "schoolvax_total_exempt_rel_count",
  "Religious Exemption (%)"        = "schoolvax_total_exempt_rel_rate"
)

sy_col <- intersect(c("School Year", "Academic Year", "Year", "school_year_q"), names(raw_k))[1]

k_co <- raw_k %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
    start_yr = suppressWarnings(as.integer(substr(.data[[sy_col]], 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    m_name = k_measure_map[str_squish(`Measure Names`)],
    raw_num = suppressWarnings(as.numeric(gsub("[,%]", "", `Measure Values`))),
    val = ifelse(grepl("_rate$", m_name) & !is.na(raw_num) & raw_num <= 1.05, round(raw_num * 100, 2), round(raw_num, 2))
  ) %>%
  left_join(nc_fips, by = "county_clean") %>%
  mutate(geography = ifelse(county_clean %in% c("NORTH CAROLINA", "STATE", "STATEWIDE"), "37", geography)) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(m_name), !is.na(val)) %>%
  group_by(geography, time, m_name) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = m_name, values_from = val)

k_st <- k_co %>%
  filter(nchar(geography) == 5) %>%
  group_by(time) %>%
  summarise(
    enrollment                       = sum(enrollment, na.rm = TRUE),
    schoolvax_all_req_count          = sum(schoolvax_all_req_count, na.rm = TRUE),
    schoolvax_provisional_count      = sum(schoolvax_provisional_count, na.rm = TRUE),
    schoolvax_noncompliant_count     = sum(schoolvax_noncompliant_count, na.rm = TRUE),
    schoolvax_total_exempt_med_count = sum(schoolvax_total_exempt_med_count, na.rm = TRUE),
    schoolvax_total_exempt_rel_count = sum(schoolvax_total_exempt_rel_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    geography = "37",
    schoolvax_all_req_rate          = round(schoolvax_all_req_count / enrollment * 100, 2),
    schoolvax_provisional_rate      = round(schoolvax_provisional_count / enrollment * 100, 2),
    schoolvax_noncompliant_rate     = round(schoolvax_noncompliant_count / enrollment * 100, 2),
    schoolvax_total_exempt_med_rate = round(schoolvax_total_exempt_med_count / enrollment * 100, 2),
    schoolvax_total_exempt_rel_rate = round(schoolvax_total_exempt_rel_count / enrollment * 100, 2)
  )

data_school <- bind_rows(k_co %>% filter(geography != "37"), k_st) %>%
  mutate(age = "Kindergarten") %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time, age)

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
cat("North Carolina Kindergarten Survey ingestion complete!\n")
