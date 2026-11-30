# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ks -> schoolvax/schoolvax_ks)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Kindergarten Immunization Survey and 30-student record sample conducted across public and private schools by KDHE, distinct from KSWebIZ IIS registry data.
# =============================================================================
# Kansas Department of Health and Environment (KDHE School Survey) Ingestion
# Source: KDHE Kindergarten School Entry Immunization Dashboard (Tableau Server)
#   https://www.kdhe.ks.gov/2016/Kindergarten-Immunization-Data
#   Tableau Server: https://kshealthdata.kdhe.ks.gov/t/KDHE/views/SchoolEntryDashboard-v3/
#   All 105 Kansas Counties + Statewide (2019-2020 through 2025-2026)
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(readr)
library(jsonlite)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Kansas FIPS lookup (State = "20", 105 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ks_fips <- all_fips %>%
  filter(state == "KS", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ks_base <- "https://kshealthdata.kdhe.ks.gov/t/KDHE/views/SchoolEntryDashboard-v3/"
ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_ks_csv <- function(view_name, extra_query = list()) {
  q <- c(list(":embed" = "y", ":isGuestRedirectFromVizportal" = "y", ":showVizHome" = "no"), extra_query)
  resp <- httr::GET(
    paste0(ks_base, view_name, ".csv"),
    query = q,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::timeout(45)
  )
  httr::stop_for_status(resp)
  txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  suppressMessages(readr::read_csv(I(txt), col_types = readr::cols(.default = "c"), show_col_types = FALSE))
}

# 1. Fetch County Coverage across all 105 counties and academic years
cat("Fetching Kansas Kindergarten County Coverage CSV across all 105 counties...\n")
cur_yr <- as.integer(format(Sys.Date(), "%Y"))
acad_years <- sprintf("%d-%d", 2018:cur_yr, 2019:(cur_yr + 1L))

cov_dfs <- list()
cov_all <- tryCatch(fetch_ks_csv("CountyCoverage", list("County" = "", "Academic Year" = "")), error = function(e) NULL)
if (!is.null(cov_all) && nrow(cov_all) > 0) cov_dfs[[1]] <- cov_all

# Also query each academic year explicitly to ensure multi-year history is captured
for (ay in acad_years) {
  df_ay <- tryCatch(fetch_ks_csv("CountyCoverage", list("County" = "", "Academic Year" = ay)), error = function(e) NULL)
  if (!is.null(df_ay) && nrow(df_ay) > 0) {
    cov_dfs[[length(cov_dfs) + 1L]] <- df_ay
  }
}

raw_cov <- bind_rows(cov_dfs) %>% distinct()
vroom::vroom_write(raw_cov, "raw/ks_county_coverage.csv.gz", delim = ",")
cat("  County coverage rows:", nrow(raw_cov), "\n")

# 2. Fetch Statewide Exemptions + Statewide Coverage
cat("Fetching Kansas Statewide Exemptions & County Exemptions...\n")
st_ex_dfs <- list()
for (ay in c("", acad_years)) {
  df_se <- tryCatch(fetch_ks_csv("StatewideCoverage", list("Academic Year" = ay)), error = function(e) NULL)
  if (!is.null(df_se) && nrow(df_se) > 0) st_ex_dfs[[length(st_ex_dfs) + 1L]] <- df_se
}
raw_st_ex <- bind_rows(st_ex_dfs) %>% distinct()
vroom::vroom_write(raw_st_ex, "raw/ks_statewide_exemptions.csv.gz", delim = ",")

# Fetch County Exemptions via VizQL bootstrapSession on CountyExemption (or CSV across county names)
co_ex_dfs <- list()
r_ce_init <- tryCatch(fetch_ks_csv("CountyExemption", list("County" = "", "County (Exemption)" = "")), error = function(e) NULL)
if (!is.null(r_ce_init) && nrow(r_ce_init) > 0 && length(unique(r_ce_init$County)) > 5) {
  co_ex_dfs[[1]] <- r_ce_init
} else {
  # Query via VizQL startSession + bootstrapSession + filter-all on CountyExemption
  h_ks <- httr::handle("https://kshealthdata.kdhe.ks.gov")
  rs <- tryCatch(httr::POST(
    "https://kshealthdata.kdhe.ks.gov/vizql/t/KDHE/w/SchoolEntryDashboard-v3/v/CountyExemption/startSession/viewing?:embed=y&:isGuestRedirectFromVizportal=y&:showVizHome=no",
    body = "", encode = "raw", handle = h_ks, httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Tableau-Viz-Path" = "/t/KDHE/w/SchoolEntryDashboard-v3#0"),
    httr::timeout(30)
  ), error = function(e) NULL)
  if (!is.null(rs) && httr::status_code(rs) == 200) {
    cfg <- jsonlite::fromJSON(httr::content(rs, as = "text", encoding = "UTF-8"))
    gsh <- httr::headers(rs)[["global-session-header"]]
    rb <- httr::POST(
      paste0("https://kshealthdata.kdhe.ks.gov", cfg$vizql_root, "/bootstrapSession/sessions/", cfg$sessionid),
      body = list(sheet_id = utils::URLdecode(cfg$sheetId)), encode = "form", handle = h_ks,
      httr_cfg, httr::user_agent(ua_str),
      httr::add_headers("Accept" = "text/javascript", "Global-Session-Header" = ifelse(is.null(gsh), "", gsh)),
      httr::timeout(45)
    )
    bt <- httr::content(rb, as = "text", encoding = "UTF-8")
    m1 <- regexpr("^[0-9]+;", bt); l1 <- as.integer(substr(bt, 1, attr(m1, "match.length") - 1))
    ch0 <- jsonlite::fromJSON(substr(bt, attr(m1, "match.length") + 1, attr(m1, "match.length") + l1), simplifyVector = FALSE)
    zones <- ch0$worldUpdate$applicationPresModel$workbookPresModel$dashboardPresModel$zones
    for (zv in zones) {
      qf <- zv$presModelHolder$quickFilterDisplay$quickFilter
      if (!is.null(qf) && grepl("County", qf$fn, ignore.case = TRUE)) {
        httr::POST(
          paste0("https://kshealthdata.kdhe.ks.gov", cfg$vizql_root, "/sessions/", cfg$sessionid, "/commands/tabdoc/categorical-filter-by-index"),
          body = list(
            visualIdPresModel = jsonlite::toJSON(list(worksheet = zv$worksheet, dashboard = utils::URLdecode(cfg$sheetId)), auto_unbox = TRUE),
            globalFieldName   = qf$fn,
            membershipTarget  = "filter",
            filterUpdateType  = "filter-all",
            filterIndices     = "[]"
          ),
          encode = "form", handle = h_ks, httr_cfg, httr::user_agent(ua_str),
          httr::add_headers("Accept" = "text/javascript", "X-Tsi-Active-Tab" = utils::URLdecode(cfg$sheetId),
                            "Global-Session-Header" = ifelse(is.null(gsh), "", gsh)),
          httr::timeout(30)
        )
      }
    }
    r_ce_all <- httr::GET(
      paste0(ks_base, "CountyExemption.csv?:embed=y&:showVizHome=no"),
      handle = h_ks, httr_cfg, httr::user_agent(ua_str), httr::timeout(40)
    )
    if (httr::status_code(r_ce_all) == 200) {
      co_ex_dfs[[1]] <- suppressMessages(readr::read_csv(I(httr::content(r_ce_all, as = "text", encoding = "UTF-8")),
                                                         col_types = readr::cols(.default = "c"), show_col_types = FALSE))
    }
  }
}

raw_co_ex <- bind_rows(co_ex_dfs) %>% distinct()
if (nrow(raw_co_ex) > 0) vroom::vroom_write(raw_co_ex, "raw/ks_county_exemptions.csv.gz", delim = ",")

vax_map <- c(
  "REQUIRED" = "schoolvax_all_req_rate",
  "DTAP"     = "schoolvax_dtap_rate",
  "IPV"      = "schoolvax_polio_rate",
  "MMR"      = "schoolvax_mmr_rate",
  "VAR"      = "schoolvax_varicella_rate",
  "PCV"      = "schoolvax_pcv_rate",
  "HIB"      = "schoolvax_hib_rate",
  "HEPA"     = "schoolvax_hepa_rate",
  "HEPB"     = "schoolvax_hepb_rate"
)

cov_long <- raw_cov %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
    start_yr = suppressWarnings(as.integer(substr(`Academic Year`, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    measure = vax_map[toupper(str_squish(Vaccine))],
    raw_v = suppressWarnings(as.numeric(gsub("%", "", `County Coverage`))),
    val = ifelse(!is.na(raw_v) & raw_v <= 1.05 & !grepl("%", `County Coverage`), round(raw_v * 100, 2), round(raw_v, 2))
  ) %>%
  left_join(ks_fips, by = "county_clean") %>%
  mutate(geography = ifelse(county_clean %in% c("KANSAS", "STATE", "STATEWIDE"), "20", geography)) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(measure), !is.na(val)) %>%
  select(geography, time, measure, val)

# Compute statewide mean/median or pull statewide exemptions
st_cov_long <- cov_long %>%
  filter(nchar(geography) == 5) %>%
  group_by(time, measure) %>%
  summarise(val = round(mean(val, na.rm = TRUE), 2), .groups = "drop") %>%
  mutate(geography = "20")

ex_map <- function(x) {
  xl <- tolower(str_squish(x))
  case_when(
    grepl("medical", xl)   ~ "schoolvax_total_exempt_med_rate",
    grepl("religious", xl) ~ "schoolvax_total_exempt_rel_rate",
    grepl("total", xl)     ~ "schoolvax_total_exempt_rate",
    TRUE                   ~ NA_character_
  )
}

st_ex_long <- raw_st_ex %>%
  mutate(
    geography = "20",
    start_yr = suppressWarnings(as.integer(substr(`Academic Year`, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    measure = ex_map(`Exemption Type`),
    val = round(suppressWarnings(as.numeric(gsub("%", "", `Exemption Rate`))), 2)
  ) %>%
  filter(!is.na(start_yr), !is.na(measure), !is.na(val)) %>%
  select(geography, time, measure, val)

co_ex_long <- if (nrow(raw_co_ex) > 0 && all(c("Academic Year", "Exemption Type", "County") %in% names(raw_co_ex))) {
  val_col <- intersect(c("Exemption String", "Exemption"), names(raw_co_ex))[1]
  raw_co_ex %>%
    mutate(
      county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
      start_yr = suppressWarnings(as.integer(substr(`Academic Year`, 1, 4))),
      time = sprintf("%04d-09-01", start_yr),
      measure = ex_map(`Exemption Type`),
      raw_v = suppressWarnings(as.numeric(gsub("%", "", .data[[val_col]]))),
      val = ifelse(val_col == "Exemption" & !is.na(raw_v) & raw_v <= 1.0, round(raw_v * 100, 2), round(raw_v, 2))
    ) %>%
    left_join(ks_fips, by = "county_clean") %>%
    filter(!is.na(geography), !is.na(start_yr), !is.na(measure), !is.na(val)) %>%
    select(geography, time, measure, val)
} else {
  tibble()
}

data_ks <- bind_rows(cov_long, st_cov_long, st_ex_long, co_ex_long) %>%
  group_by(geography, time, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  mutate(age = "Kindergarten") %>%
  relocate(geography, time, age) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_ks, "standard/data.csv.gz", delim = ",")
cat("Saved KS standard/data.csv.gz:", nrow(data_ks), "rows x", ncol(data_ks), "cols\n")

raw_state <- list(
  rows = nrow(data_ks),
  hash = digest::digest(data_ks)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Kansas KDHE Kindergarten ingestion complete!\n")
