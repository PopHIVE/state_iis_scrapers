# =============================================================================
# Wyoming WyIR Immunization Coverage Rate Dashboards Ingestion
# Source: Wyoming Department of Health — WyIR Coverage Rate Dashboards (Tableau Public)
#   https://health.wyo.gov/publichealth/immunization/wyoming-immunization-registry/
#   Workbook: https://public.tableau.com/views/WYImmunizationCoverageRateDashboards/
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

# Load Wyoming FIPS lookup (State = "56", 23 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
wy_fips <- all_fips %>%
  filter(state == "WY", nchar(geography) == 5) %>%
  mutate(
    county_raw_nm = str_remove(geography_name, "\\s+County$"),
    county_clean = toupper(str_squish(county_raw_nm))
  ) %>%
  select(geography, county_raw_nm, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)
wb_base <- "https://public.tableau.com/views/WYImmunizationCoverageRateDashboards/"

fetch_wy_csv <- function(sheet, query_list = list(`:showVizHome` = "no")) {
  r <- httr::GET(paste0(wb_base, sheet, ".csv"), query = query_list,
                 httr_cfg, httr::user_agent(ua_str), httr::timeout(45))
  httr::stop_for_status(r)
  readr::read_csv(I(httr::content(r, as = "text", encoding = "UTF-8")),
                  col_types = cols(.default = "c"), show_col_types = FALSE)
}

parse_pct <- function(x) suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))

map_wy_vax <- function(v) {
  v_up <- toupper(str_squish(as.character(v)))
  case_when(
    grepl("COMPLETED SERIES|4313314", v_up) ~ "iis_7series_rate",
    grepl("DTAP", v_up)                     ~ "iis_dtap_rate",
    grepl("TDAP", v_up)                     ~ "iis_tdap_rate",
    grepl("POLIO|IPV", v_up)                ~ "iis_polio_rate",
    grepl("MMR", v_up)                      ~ "iis_mmr_rate",
    grepl("HIB", v_up)                      ~ "iis_hib_rate",
    grepl("HEP\\s*B", v_up)                 ~ "iis_hepb_rate",
    grepl("HEP\\s*A", v_up)                 ~ "iis_hepa_rate",
    grepl("VARICELLA", v_up)                ~ "iis_varicella_rate",
    grepl("PCV", v_up)                      ~ "iis_pcv_rate",
    grepl("PPSV|PNEUMO", v_up)              ~ "iis_pneumococcal_rate",
    grepl("ROTA", v_up)                     ~ "iis_rotavirus_rate",
    grepl("2 DOSES OF HPV|^HPV$", v_up)     ~ "iis_hpv_rate",
    grepl("1 DOSE OF HPV", v_up)            ~ "iis_hpv_1dose_rate",
    grepl("MENING|MENACWY", v_up) & !grepl("MEN\\s*B|MENB", v_up) ~ "iis_meningococcal_rate",
    grepl("MEN\\s*B|MENB", v_up)            ~ "iis_menb_rate",
    grepl("ZOSTER", v_up)                   ~ "iis_zoster_rate",
    TRUE ~ NA_character_
  )
}

# =============================================================================
# 1. Statewide Dashboards (Child, Adolescent, Adult)
# =============================================================================
cat("Fetching Wyoming WyIR Statewide Child, Adolescent, and Adult CSVs...\n")
st_child <- fetch_wy_csv("ChildStatewideDashboard")
st_adol  <- fetch_wy_csv("AdolescentStatewideDashboard")
st_adult <- fetch_wy_csv("AdultStatewideDashboard2")

vroom::vroom_write(st_child, "raw/wy_child_statewide.csv.gz", delim = ",")
vroom::vroom_write(st_adol,  "raw/wy_adolescent_statewide.csv.gz", delim = ",")
vroom::vroom_write(st_adult, "raw/wy_adult_statewide.csv.gz", delim = ",")

# =============================================================================
# 2. County Dashboards across all 23 Wyoming Counties
# =============================================================================
cat("Fetching Wyoming WyIR County Childhood (2018-present across all 23 counties)...\n")
co_child_list <- list()
for (cn in wy_fips$county_raw_nm) {
  df_c <- tryCatch(fetch_wy_csv("ChildCountyDashboard", list(`Select a County` = cn, `:showVizHome` = "no")),
                   error = function(e) tibble())
  if (nrow(df_c) > 0) co_child_list[[cn]] <- df_c
}
co_child <- bind_rows(co_child_list) %>% distinct()
vroom::vroom_write(co_child, "raw/wy_child_county.csv.gz", delim = ",")

cat("Fetching Wyoming WyIR County Adolescent & Adult CSVs...\n")
co_adol <- fetch_wy_csv("Adol_CountyDashboard")
co_adult_zost <- fetch_wy_csv("AdultCountyDashboard", list(`p.AdultVaccines (No All)` = "Zoster", `:showVizHome` = "no"))
co_adult_ppsv <- tryCatch(fetch_wy_csv("AdultCountyDashboard", list(`p.AdultVaccines (No All)` = "PPSV23", `:showVizHome` = "no")),
                          error = function(e) tibble())
co_adult <- bind_rows(co_adult_zost, co_adult_ppsv) %>% distinct()

vroom::vroom_write(co_adol,  "raw/wy_adolescent_county.csv.gz", delim = ",")
vroom::vroom_write(co_adult, "raw/wy_adult_county.csv.gz", delim = ",")

map_wy_geo <- function(g) {
  g_cl <- toupper(str_squish(str_remove(as.character(g), "(?i)\\s+COUNTY$")))
  ifelse(g_cl %in% c("WYOMING", "STATE", "STATEWIDE"), "56",
         wy_fips$geography[match(g_cl, wy_fips$county_clean)])
}

long_rows <- bind_rows(
  st_child %>% transmute(geography = "56", yr = Year, age = "19-35 Months", vax = `Vaccine Type`, val = parse_pct(`Avg. Coverage Rate`)),
  co_child %>% transmute(geography = map_wy_geo(Geography), yr = Year, age = "19-35 Months", vax = `Vaccine Type`, val = parse_pct(`Avg. Coverage Rate`)),
  st_adol  %>% transmute(geography = "56", yr = Year, age = "13-17 Years", vax = `Vaccine Type`, val = parse_pct(`Avg. Coverage Rate`)),
  co_adol  %>% transmute(geography = map_wy_geo(Geography), yr = Year, age = "13-17 Years", vax = `Vaccine Type`, val = parse_pct(`Avg. Coverage Rate`)),
  st_adult %>% transmute(geography = "56", yr = Year, age = "Adults", vax = `Vaccine Type`, val = parse_pct(`Avg. Coverage Rate`)),
  co_adult %>% transmute(geography = map_wy_geo(Geography), yr = Year, age = "Adults", vax = `Vaccine Type`, val = parse_pct(`Avg. Coverage Rate`))
) %>%
  mutate(
    yr_int = suppressWarnings(as.integer(yr)),
    time = sprintf("%04d-01-01", yr_int),
    col = map_wy_vax(vax)
  ) %>%
  filter(!is.na(geography), !is.na(yr_int), !is.na(col), !is.na(val))

data_wy <- long_rows %>%
  group_by(geography, time, age, col) %>%
  summarise(val = round(mean(val, na.rm = TRUE), 2), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_wy, "standard/data.csv.gz", delim = ",")
cat("Saved WY standard/data.csv.gz:", nrow(data_wy), "rows x", ncol(data_wy), "cols\n")

raw_state <- list(
  rows = nrow(data_wy),
  hash = digest::digest(data_wy)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Wyoming WyIR ingestion complete!\n")
