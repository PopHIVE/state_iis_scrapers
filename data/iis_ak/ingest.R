# =============================================================================
# Alaska VacTrAK & AK DOH Immunization Data Ingestion
# Source 1: Alaska DOH VacTrAK COVID-19 Borough & Statewide ArcGIS Hosted Tables
#   Boroughs: https://services1.arcgis.com/WzFsmainVTuD5KML/arcgis/rest/services/Vaccine_Data_A2__Vaccine_Administration_by_Borough_Hosted_Table/FeatureServer/0
#   Statewide: https://services1.arcgis.com/WzFsmainVTuD5KML/arcgis/rest/services/Vaccine_Data_B__Statwide_Vaccine_Administration_by_Date_Hosted_Table/FeatureServer/0
# Source 2: Alaska DOH Quarterly VacTrAK Vaccination Coverage Report PDF
#   https://health.alaska.gov/media/4s3oy5tq/ak-vaccination-coverage-q32026_ada.pdf
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(pdftools)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ak_valid_fips <- all_fips %>% filter(state == "AK") %>% pull(geography)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_arcgis_table <- function(service_url) {
  out <- list()
  offset <- 0L
  repeat {
    r <- httr::GET(
      paste0(service_url, "/query"),
      query = list(where = "1=1", outFields = "*", resultOffset = offset, resultRecordCount = 2000L, f = "json"),
      httr_cfg, httr::user_agent(ua_str), httr::timeout(60)
    )
    httr::stop_for_status(r)
    j <- jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), flatten = TRUE)
    if (is.null(j$features) || length(j$features) == 0 || nrow(j$features) == 0) break
    df <- as_tibble(j$features)
    names(df) <- str_remove(names(df), "^attributes\\.")
    out[[length(out) + 1L]] <- df
    if (!isTRUE(j$exceededTransferLimit) && nrow(df) < 2000L) break
    offset <- offset + nrow(df)
  }
  bind_rows(out)
}

# =============================================================================
# PART 1: VacTrAK Borough & Statewide COVID-19 Vaccinations (ArcGIS)
# =============================================================================
cat("Fetching Alaska VacTrAK Borough & Statewide ArcGIS tables...\n")
raw_bor <- fetch_arcgis_table("https://services1.arcgis.com/WzFsmainVTuD5KML/arcgis/rest/services/Vaccine_Data_A2__Vaccine_Administration_by_Borough_Hosted_Table/FeatureServer/0")
raw_st  <- fetch_arcgis_table("https://services1.arcgis.com/WzFsmainVTuD5KML/arcgis/rest/services/Vaccine_Data_B__Statwide_Vaccine_Administration_by_Date_Hosted_Table/FeatureServer/0")

vroom::vroom_write(raw_bor, "raw/ak_vactrak_borough_covid.csv.gz", delim = ",")
vroom::vroom_write(raw_st,  "raw/ak_vactrak_statewide_covid.csv.gz", delim = ",")

st_dated <- raw_st %>%
  mutate(
    ms = suppressWarnings(as.numeric(Admin_Date)),
    dt = ifelse(!is.na(ms) & ms > 1e11,
                as.character(as.Date(as.POSIXct(ms / 1000, origin = "1970-01-01", tz = "UTC"))),
                NA_character_),
    ym = substr(dt, 1, 7)
  ) %>%
  filter(!is.na(dt), grepl("^202[0-9]", dt))

max_ak_dt <- max(st_dated$dt, na.rm = TRUE)

st_monthly <- st_dated %>%
  group_by(ym) %>%
  slice_max(order_by = dt, n = 1, with_ties = FALSE) %>%
  ungroup()

st_resp_long <- bind_rows(
  st_monthly %>% transmute(geography = "02", time = dt, age = "All",
                           iis_covid_count = as.numeric(All_VaxCom_Count_Cum),
                           iis_covid_rate  = round(as.numeric(All_VaxCom_Perc_Cum) * 100, 2)),
  st_monthly %>% transmute(geography = "02", time = dt, age = "18+ Years",
                           iis_covid_count = as.numeric(F18Up_VaxCom_Count_Cum),
                           iis_covid_rate  = round(as.numeric(F18Up_VaxCom_Perc_Cum) * 100, 2)),
  st_monthly %>% transmute(geography = "02", time = dt, age = "65+ Years",
                           iis_covid_count = as.numeric(F65Up_VaxCom_Count_Cum),
                           iis_covid_rate  = round(as.numeric(F65Up_VaxCom_Perc_Cum) * 100, 2))
)

bor_mapped <- raw_bor %>%
  mutate(
    bcode = suppressWarnings(as.integer(Borough_Code)),
    geography = ifelse(!is.na(bcode), sprintf("02%03d", bcode), NA_character_)
  ) %>%
  filter(geography %in% ak_valid_fips)

bor_resp_long <- bind_rows(
  bor_mapped %>% transmute(geography, time = max_ak_dt, age = "All",
                           iis_covid_count = as.numeric(All_VaxCom_Count),
                           iis_covid_rate  = round(as.numeric(All_VaxCom_Perc) * 100, 2)),
  bor_mapped %>% transmute(geography, time = max_ak_dt, age = "18+ Years",
                           iis_covid_count = as.numeric(F18Up_VaxCom_Count),
                           iis_covid_rate  = round(as.numeric(F18Up_VaxCom_Perc) * 100, 2)),
  bor_mapped %>% transmute(geography, time = max_ak_dt, age = "65+ Years",
                           iis_covid_count = as.numeric(F65Up_VaxCom_Count),
                           iis_covid_rate  = round(as.numeric(F65Up_VaxCom_Perc) * 100, 2)),
  bor_mapped %>% transmute(geography, time = max_ak_dt, age = "12-18 Years",
                           iis_covid_count = NA_real_,
                           iis_covid_rate  = round(as.numeric(F12_18_VaxCom_Perc) * 100, 2))
)

data_resp <- bind_rows(bor_resp_long, st_resp_long) %>%
  filter(!is.na(iis_covid_rate) | !is.na(iis_covid_count)) %>%
  group_by(geography, time, age) %>%
  summarise(
    iis_covid_count = if (all(is.na(iis_covid_count))) NA_real_ else first(na.omit(iis_covid_count)),
    iis_covid_rate  = if (all(is.na(iis_covid_rate))) NA_real_ else first(na.omit(iis_covid_rate)),
    .groups = "drop"
  ) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

# =============================================================================
# PART 2: VacTrAK Quarterly Childhood Coverage PDF
# =============================================================================
cat("Downloading Alaska VacTrAK Quarterly Vaccination Coverage PDF...\n")
pdf_u <- "https://health.alaska.gov/media/4s3oy5tq/ak-vaccination-coverage-q32026_ada.pdf"
pdf_d <- "raw/ak_vactrak_q3_2026.pdf"
rp <- tryCatch(httr::GET(pdf_u, httr_cfg, httr::user_agent(ua_str),
                         httr::write_disk(pdf_d, overwrite = TRUE), httr::timeout(45)), error = function(e) NULL)
if (!is.null(rp) && httr::status_code(rp) == 200) {
  ptxt <- paste(pdftools::pdf_text(pdf_d), collapse = " ")
  asof_m <- str_match(ptxt, "as\\s+of\\s+([A-Za-z]+\\s+[0-9]{1,2},\\s*20[0-9]{2})")
  q_dt <- if (!is.na(asof_m[1, 2])) as.character(as.Date(asof_m[1, 2], format = "%B %d, %Y")) else "2026-09-30"
  s7_m <- str_match(ptxt, "7-vaccine\\s+series\\s+for\\s+children.+?in\\s+Alaska\\s+is\\s+([0-9.]+)%|7-vaccine\\s+series\\s+in\\s+Alaska\\s+is\\s+([0-9.]+)%")
  s7_val <- suppressWarnings(as.numeric(coalesce(s7_m[1, 2], s7_m[1, 3])))
  if (!is.na(s7_val)) {
    data_routine <- tibble(geography = "02", time = q_dt, age = "19-35 Months", iis_7series_rate = s7_val)
    vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
    cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")
  }
}

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(data_resp)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Alaska VacTrAK ingestion complete!\n")
