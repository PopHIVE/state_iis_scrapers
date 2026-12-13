# =============================================================================
# District of Columbia DOCIIS & DC Health Immunization Data Ingestion
# Source 1: DC GIS / DC Health DOCIIS COVID-19 Vaccination ArcGIS FeatureServers
#   Ward Coverage: https://services.arcgis.com/neT9SoYxizqTHZPH/arcgis/rest/services/DC_COVID_19_Vaccine_Coverage_by_Ward/FeatureServer/0
#   Demographics:  https://services.arcgis.com/neT9SoYxizqTHZPH/arcgis/rest/services/DC_COVID_19_Vaccine_Demographics/FeatureServer/0
# Source 2: DC Health MMR Vaccine Dashboard (DC Immunization Registry), monthly PDFs
#   https://dchealth.dc.gov/publication/mmr-vaccination-rates-dc
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_arcgis_all <- function(service_url) {
  out <- list()
  offset <- 0L
  repeat {
    r <- httr::GET(
      paste0(service_url, "/query"),
      query = list(where = "1=1", outFields = "*", resultOffset = offset, resultRecordCount = 2000L, f = "json"),
      httr_cfg, httr::user_agent(ua_str), httr::timeout(180)  # demographics query takes ~60 s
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

cat("Fetching District of Columbia DOCIIS ArcGIS Vaccination tables...\n")
ward_df <- fetch_arcgis_all("https://services.arcgis.com/neT9SoYxizqTHZPH/arcgis/rest/services/DC_COVID_19_Vaccine_Coverage_by_Ward/FeatureServer/0")
demo_df <- fetch_arcgis_all("https://services.arcgis.com/neT9SoYxizqTHZPH/arcgis/rest/services/DC_COVID_19_Vaccine_Demographics/FeatureServer/0")

vroom::vroom_write(ward_df, "raw/dc_covid_ward.csv.gz", delim = ",")
vroom::vroom_write(demo_df, "raw/dc_covid_demographics.csv.gz", delim = ",")

epoch_to_iso <- function(ms) {
  ms_num <- suppressWarnings(as.numeric(ms))
  ifelse(!is.na(ms_num) & ms_num > 1e11,
         as.character(as.Date(as.POSIXct(ms_num / 1000, origin = "1970-01-01", tz = "UTC"))),
         NA_character_)
}

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

dc_date <- max(c(epoch_to_iso(ward_df$MAX_DATE), epoch_to_iso(demo_df$MAX_DATE)), na.rm = TRUE)
if (is.na(dc_date)) dc_date <- "2023-07-15"

tot_vax_all <- sum(suppressWarnings(as.numeric(ward_df$VACCINATED_ALL)), na.rm = TRUE)
tot_vax_65  <- sum(suppressWarnings(as.numeric(ward_df$VACCINATED_65_PLUS)), na.rm = TRUE)
mean_cov_all <- scale_pct(ward_df$COVERAGE_ALL)
mean_cov_65  <- scale_pct(ward_df$COVERAGE_65_PLUS)

overall_rows <- bind_rows(
  tibble(
    geography = "11",
    time = dc_date,
    age = "All",
    iis_covid_count = tot_vax_all,
    iis_covid_rate = if (any(!is.na(mean_cov_all))) round(mean(mean_cov_all, na.rm = TRUE), 2) else NA_real_
  ),
  tibble(
    geography = "11",
    time = dc_date,
    age = "65+",
    iis_covid_count = tot_vax_65,
    iis_covid_rate = if (any(!is.na(mean_cov_65))) round(mean(mean_cov_65, na.rm = TRUE), 2) else NA_real_
  )
)

age_rows <- demo_df %>%
  mutate(
    age = str_squish(as.character(AGE_GROUP)),
    vax = suppressWarnings(as.numeric(VACCINATED)),
    doses = suppressWarnings(as.numeric(TOTAL_DOSES))
  ) %>%
  filter(!is.na(age), nzchar(age), !toupper(age) %in% c("UNKNOWN", "NULL", "NA")) %>%
  group_by(age) %>%
  summarise(
    iis_covid_count = sum(vax, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(geography = "11", time = dc_date, iis_covid_rate = NA_real_)

data_dc <- bind_rows(overall_rows, age_rows) %>%
  group_by(geography, time, age) %>%
  summarise(
    iis_covid_count = max(iis_covid_count, na.rm = TRUE),
    iis_covid_rate = if (all(is.na(iis_covid_rate))) NA_real_ else first(na.omit(iis_covid_rate)),
    .groups = "drop"
  ) %>%
  mutate(iis_covid_count = ifelse(is.infinite(iis_covid_count), NA_real_, iis_covid_count)) %>%
  relocate(geography, time, age) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_dc, "standard/data.csv.gz", delim = ",")
cat("Saved DC standard/data.csv.gz:", nrow(data_dc), "rows x", ncol(data_dc), "cols\n")

raw_state <- list(
  ward_rows = nrow(ward_df),
  demo_rows = nrow(demo_df),
  hash = digest::digest(list(ward_df, demo_df))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
# =============================================================================
# PART 2: DC Health MMR Vaccine Dashboard (DC Immunization Registry)
# =============================================================================
# Monthly one-page PDFs: MMR 2+ dose coverage at age 5 for DC overall, by ward
# (not county-equivalents; not kept), and DC-wide by race, ethnicity, and sex.
# Most editions are image-only PDFs, so their values are transcribed by hand
# into raw/dc_mmr_dashboard_values.csv.gz (one row per value, keyed by PDF file
# name). Each run checks the listing page: a new PDF with a text layer gets its
# overall rate added automatically; an image-only PDF raises a warning until
# its values are added to the CSV.
cat("Checking DC Health MMR vaccination dashboard PDFs...\n")
dc_mmr_listing <- "https://dchealth.dc.gov/publication/mmr-vaccination-rates-dc"
dc_mmr_values_path <- "raw/dc_mmr_dashboard_values.csv.gz"
dc_mmr_vals <- vroom::vroom(dc_mmr_values_path, col_types = vroom::cols(.default = "c"),
                            show_col_types = FALSE, altrep = FALSE)

lst <- tryCatch(httr::GET(dc_mmr_listing, httr_cfg, httr::user_agent(ua_str), httr::timeout(60)),
                error = function(e) NULL)
if (!is.null(lst) && httr::status_code(lst) == 200) {
  hrefs <- unique(str_match_all(httr::content(lst, as = "text", encoding = "UTF-8"),
                                'href="([^"]+\\.pdf)"')[[1]][, 2])
  hrefs <- hrefs[grepl("MMR", hrefs, ignore.case = TRUE)]
  new_rows <- list()
  for (h in hrefs) {
    u <- if (grepl("^https?://", h)) h else paste0("https://dchealth.dc.gov", h)
    fn <- utils::URLdecode(basename(h))
    if (fn %in% dc_mmr_vals$file) next
    tmp <- tempfile(fileext = ".pdf")
    ok <- tryCatch(httr::status_code(httr::GET(u, httr_cfg, httr::user_agent(ua_str),
                                               httr::write_disk(tmp, overwrite = TRUE), httr::timeout(90))) == 200,
                   error = function(e) FALSE)
    if (!ok) { warning("DC MMR dashboard PDF could not be downloaded: ", u); next }
    txt <- paste(pdftools::pdf_text(tmp), collapse = " ")
    ov <- str_match(txt, "Overall MMR Vaccination Rate:\\s*([0-9.]+)%\\s*\\(([0-9,]+)")
    dt <- str_match(txt, "Data refreshed on:\\s*([0-9]{1,2}/[0-9]{1,2}/20[0-9]{2})")[1, 2]
    if (is.na(ov[1, 1]) || is.na(dt)) {
      warning("DC MMR dashboard PDF has no readable text (image-only): ", fn,
              ". Transcribe its values into ", dc_mmr_values_path, ".")
      next
    }
    new_rows[[length(new_rows) + 1]] <- tibble(
      file = fn, url = u, refresh_date = format(as.Date(dt, "%m/%d/%Y"), "%Y-%m-%d"),
      extraction = "pdf_text", dimension = "overall", group = "Overall",
      rate = ov[1, 2], dc_residents_label = gsub(",", "", ov[1, 3])
    )
  }
  if (length(new_rows)) {
    dc_mmr_vals <- bind_rows(dc_mmr_vals, bind_rows(new_rows))
    vroom::vroom_write(dc_mmr_vals, dc_mmr_values_path, delim = ",")
  }
} else {
  warning("DC MMR dashboard listing page could not be read; using stored values only.")
}

mmr_raw_state <- unname(tools::md5sum(dc_mmr_values_path))
if (!identical(process$mmr_raw_state, mmr_raw_state)) {
  data_mmr <- dc_mmr_vals %>%
    transmute(
      geography = "11",
      time = refresh_date,
      age = "5 Years",
      race_ethnicity = ifelse(dimension %in% c("race", "ethnicity"), group, "Overall"),
      sex = ifelse(dimension == "sex", group, "Overall"),
      iis_mmr_2dose_rate = as.numeric(rate)
    ) %>%
    distinct(geography, time, age, race_ethnicity, sex, .keep_all = TRUE) %>%
    arrange(time, race_ethnicity != "Overall" | sex != "Overall", race_ethnicity, sex)
  vroom::vroom_write(data_mmr, "standard/data_mmr.csv.gz", delim = ",")
  cat("  Saved standard/data_mmr.csv.gz:", nrow(data_mmr), "rows x", ncol(data_mmr), "cols\n")
  process$mmr_raw_state <- mmr_raw_state
  dcf::dcf_process_record(updated = process)
}
cat("District of Columbia DOCIIS ingestion complete!\n")
