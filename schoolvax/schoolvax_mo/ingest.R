# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_mo -> schoolvax/schoolvax_mo)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Form CD-31 school compliance and medical/religious exemption survey submitted by school administrators under Section 167.181 RSMo, distinct from ShowMeVax IIS registry data.
# =============================================================================
# Missouri DHSS School Immunization Data Ingestion
# Source: Missouri Department of Health & Senior Services School Immunizations Dashboard
#   https://health.mo.gov/schools-childcare/school-immunizations-dashboard
#   Connected App JWT -> https://dataviz.mo.gov/vizportal/api/web/v1/auth/embed/signin
#   Exports CountyDownloadComb.csv (115 MO jurisdictions, 2021-present) & StateDownloadComb.csv
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(readr)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Missouri FIPS lookup (State = "29", 114 counties + St. Louis city = 115)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
mo_fips <- all_fips %>%
  filter(state == "MO", nchar(geography) == 5) %>%
  mutate(
    is_city = grepl("city$", geography_name, ignore.case = TRUE),
    county_clean = geography_name %>%
      toupper() %>%
      str_replace("\\s+CITY$", " CITY") %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Step 1: Fetch dynamic Connected App JWT from health.mo.gov
cat("Fetching Missouri Connected App JWT from health.mo.gov...\n")
host_url <- "https://health.mo.gov/schools-childcare/school-immunizations-dashboard"
host_resp <- httr::GET(host_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(45))
httr::stop_for_status(host_resp)
host_html <- paste(httr::content(host_resp, as = "text", encoding = "UTF-8"), collapse = "\n")
jwt_token <- str_match(host_html, 'token="([^"]+)"')[1, 2]
if (is.na(jwt_token) || !nzchar(jwt_token)) {
  stop("Failed to extract Tableau Connected App JWT from health.mo.gov")
}

# Step 2: Exchange JWT for Tableau session cookie on dataviz.mo.gov
mo_handle <- httr::handle("https://dataviz.mo.gov")
signin_resp <- httr::POST(
  url = "https://dataviz.mo.gov/vizportal/api/web/v1/auth/embed/signin",
  handle = mo_handle,
  body = jsonlite::toJSON(list(siteName = "missouri", jwt = jwt_token), auto_unbox = TRUE),
  encode = "raw",
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers(
    "Content-Type" = "application/json",
    "Accept" = "application/json",
    "Origin" = "https://health.mo.gov",
    "Referer" = "https://health.mo.gov/"
  ),
  httr::timeout(45)
)
httr::stop_for_status(signin_resp)

# Step 3: Download CountyDownloadComb.csv & StateDownloadComb.csv
cat("Downloading Missouri CountyDownloadComb.csv & StateDownloadComb.csv...\n")
co_resp <- httr::GET(
  url = "https://dataviz.mo.gov/t/missouri/views/SchoolHealthImmunizations/CountyDownloadComb.csv?:showVizHome=no",
  handle = mo_handle, httr_cfg, httr::user_agent(ua_str), httr::timeout(60)
)
httr::stop_for_status(co_resp)
raw_co <- readr::read_csv(I(httr::content(co_resp, as = "text", encoding = "UTF-8")),
                          col_types = cols(.default = "c"), show_col_types = FALSE)

st_resp <- httr::GET(
  url = "https://dataviz.mo.gov/t/missouri/views/SchoolHealthImmunizations/StateDownloadComb.csv?:showVizHome=no",
  handle = mo_handle, httr_cfg, httr::user_agent(ua_str), httr::timeout(60)
)
httr::stop_for_status(st_resp)
raw_st <- readr::read_csv(I(httr::content(st_resp, as = "text", encoding = "UTF-8")),
                          col_types = cols(.default = "c"), show_col_types = FALSE)

vroom::vroom_write(raw_co, "raw/mo_county_download_comb.csv.gz", delim = ",")
vroom::vroom_write(raw_st, "raw/mo_state_download_comb.csv.gz", delim = ",")
cat("  County rows:", nrow(raw_co), "| State rows:", nrow(raw_st), "\n")

parse_pct <- function(x) {
  v <- suppressWarnings(as.numeric(gsub("[,%\\s*<>]", "", as.character(x))))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

vax_slug_map <- function(v) {
  v_up <- toupper(str_squish(v))
  case_when(
    v_up == "DTAP/DT/TD/TDAP"          ~ "dtap",
    v_up == "POLIO"                    ~ "polio",
    grepl("^MMR", v_up)                ~ "mmr",
    v_up == "HEPATITIS B"              ~ "hepb",
    v_up == "VARICELLA"                ~ "varicella",
    v_up == "TDAP"                     ~ "tdap",
    grepl("^MENINGOCOCCAL", v_up)      ~ "meningococcal",
    TRUE ~ NA_character_
  )
}

status_sfx_map <- function(s) {
  s_low <- tolower(str_squish(s))
  case_when(
    grepl("fully immunized", s_low)     ~ "_rate",
    grepl("medical exemption", s_low)   ~ "_exempt_med_rate",
    grepl("religious exemption", s_low) ~ "_exempt_rel_rate",
    TRUE ~ NA_character_
  )
}

rate_co_col <- names(raw_co)[grepl("County.*Rate", names(raw_co), ignore.case = TRUE)][1]
rate_st_col <- names(raw_st)[grepl("State.*Rate", names(raw_st), ignore.case = TRUE)][1]

co_clean <- raw_co %>%
  mutate(
    cnty_up = str_remove_all(toupper(str_squish(County)), "[^A-Z0-9 ]"),
    cnty_up = str_remove(cnty_up, "\\s+COUNTY$"),
    cnty_lookup = case_when(
      cnty_up %in% c("ST LOUIS CITY", "SAINT LOUIS CITY", "CITY OF ST LOUIS") ~ "ST LOUIS CITY",
      cnty_up %in% c("ST LOUIS", "SAINT LOUIS")         ~ "ST LOUIS",
      cnty_up %in% c("ST CHARLES", "SAINT CHARLES")     ~ "ST CHARLES",
      cnty_up %in% c("ST CLAIR", "SAINT CLAIR")         ~ "ST CLAIR",
      cnty_up %in% c("ST FRANCOIS", "SAINT FRANCOIS")   ~ "ST FRANCOIS",
      cnty_up %in% c("STE GENEVIEVE", "SAINT GENEVIEVE", "ST GENEVIEVE") ~ "STE GENEVIEVE",
      cnty_up %in% c("DE KALB", "DEKALB")               ~ "DEKALB",
      TRUE ~ cnty_up
    ),
    start_yr = suppressWarnings(as.integer(substr(`School Year`, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    slug = vax_slug_map(`Vaccine Series`),
    sfx  = status_sfx_map(`Vaccine Status No alias`),
    raw_txt = str_squish(.data[[rate_co_col]]),
    is_supp = grepl("\\*|supp|<", raw_txt, ignore.case = TRUE),
    val = parse_pct(raw_txt)
  ) %>%
  left_join(mo_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(slug), !is.na(sfx))

supp_by_geo <- co_clean %>%
  group_by(geography, time) %>%
  summarise(suppressed_flag = as.integer(any(is_supp, na.rm = TRUE)), .groups = "drop")

st_clean <- raw_st %>%
  mutate(
    geography = "29",
    start_yr = suppressWarnings(as.integer(substr(`School Year`, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    slug = vax_slug_map(`Vaccine Series`),
    sfx  = status_sfx_map(`Vaccine Status No alias`),
    val  = parse_pct(.data[[rate_st_col]])
  ) %>%
  filter(!is.na(start_yr), !is.na(slug), !is.na(sfx))

all_long <- bind_rows(
  co_clean %>% filter(!is.na(val)) %>% transmute(geography, time, col = paste0("schoolvax_", slug, sfx), val),
  st_clean %>% filter(!is.na(val)) %>% transmute(geography, time, col = paste0("schoolvax_", slug, sfx), val)
)

data_mo <- all_long %>%
  group_by(geography, time, col) %>%
  summarise(val = round(mean(val, na.rm = TRUE), 2), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  left_join(supp_by_geo, by = c("geography", "time")) %>%
  mutate(suppressed_flag = coalesce(suppressed_flag, 0L)) %>%
  arrange(geography, time)

vroom::vroom_write(data_mo, "standard/data.csv.gz", delim = ",")
cat("Saved MO standard/data.csv.gz:", nrow(data_mo), "rows x", ncol(data_mo), "cols\n")

raw_state <- list(
  co_rows = nrow(raw_co),
  st_rows = nrow(raw_st),
  hash = digest::digest(list(raw_co, raw_st))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Missouri ingestion complete!\n")
