# =============================================================================
# Montana Immunization Information System (imMTrax) Data Ingestion
# Source 1: Montana DPHHS County Routine Childhood (24-35mo) & Adolescent (13yr)
#   imMTrax Reports:
#   - https://dphhs.mt.gov/assets/publichealth/Immunization/2017/2020CountyCoverageBy24months.pdf
#   - https://dphhs.mt.gov/assets/publichealth/Immunization/2017/2020CountyCoverageBy13years.pdf
# Source 2: Montana DPHHS COVID-19 Vaccination Data Public View (ArcGIS FeatureServer)
#   - https://services.arcgis.com/qnjIrwR8z5Izc0ij/arcgis/rest/services/Montana_COVID19_Vaccination_Data_Public_View/FeatureServer
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(vroom)
library(stringr)
library(pdftools)
library(tibble)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Montana FIPS lookup (State = "30", 56 counties 30001-30111)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
mt_fips <- all_fips %>%
  filter(state == "MT", nchar(geography) == 5, geography != "30113") %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_replace_all("&", "AND") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

httr_cfg <- httr::config(ssl_verifypeer = FALSE)
ua_hdr <- httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)")

# Paginated ArcGIS REST query helper
fetch_arcgis_all <- function(service_url, where = "1=1", page_size = 2000L) {
  out <- list()
  offset <- 0L
  repeat {
    resp <- httr::GET(
      paste0(service_url, "/query"),
      query = list(
        where = where,
        outFields = "*",
        returnGeometry = "false",
        resultOffset = offset,
        resultRecordCount = page_size,
        f = "json"
      ),
      httr_cfg,
      ua_hdr,
      httr::timeout(60)
    )
    httr::stop_for_status(resp)
    txt <- httr::content(resp, as = "text", encoding = "UTF-8")
    parsed <- jsonlite::fromJSON(txt, flatten = TRUE)
    feats <- parsed$features
    if (is.null(feats) || length(feats) == 0 || nrow(feats) == 0) break
    colnames(feats) <- sub("^attributes\\.", "", colnames(feats))
    out[[length(out) + 1L]] <- as_tibble(feats)
    if (nrow(feats) < page_size && !isTRUE(parsed$exceededTransferLimit)) break
    offset <- offset + nrow(feats)
  }
  bind_rows(out)
}

# Helper to parse MT DPHHS imMTrax county PDF tables while strictly stopping at
# "Total Records Reviewed" and excluding CDC NIS / NIS-Teen benchmark rows.
parse_mt_immtrax_pdf <- function(pdf_path, age_label, time_val, rate_cols) {
  pages <- pdftools::pdf_text(pdf_path)
  lines <- unlist(strsplit(paste(pages, collapse = "\n"), "\r?\n"))
  lines <- str_squish(lines)
  lines <- lines[nzchar(lines)]

  hdr_idx <- which(grepl("^Assessed\\b|\\bAssessed\\b.*%\\s*UTD", lines, ignore.case = TRUE))
  if (length(hdr_idx) == 0) stop("Could not locate table header in ", pdf_path)
  start_idx <- max(hdr_idx) + 1L

  rows <- list()
  reached_total <- FALSE

  for (i in seq(start_idx, length(lines))) {
    ln <- lines[i]
    # Hard stop if any NIS benchmark or Notes row is encountered
    if (grepl("(?i)\\bNIS\\b|National Results|^Notes:", ln)) break

    # Skip unallocated clinic footnote rows prior to Total Records Reviewed
    if (grepl("(?i)^Additional records|^Records not associated|^clinic\\b", ln)) next

    if (grepl("(?i)^Total Records Reviewed\\b", ln)) {
      rem <- str_squish(sub("(?i)^Total Records Reviewed", "", ln))
      toks <- strsplit(rem, "\\s+")[[1]]
      pop_val <- suppressWarnings(as.numeric(gsub(",", "", toks[1])))
      pct_toks <- toks[-1]
      pct_vals <- suppressWarnings(as.numeric(gsub("%", "", pct_toks)))
      vals_vec <- rep(NA_real_, length(rate_cols))
      if (length(pct_vals) > 0) {
        n_fill <- min(length(pct_vals), length(rate_cols))
        vals_vec[seq_len(n_fill)] <- pct_vals[seq_len(n_fill)]
      }
      rec <- list(
        geography = "30",
        county_raw = "Total Records Reviewed",
        time = time_val,
        age = age_label,
        iis_pop = pop_val,
        suppressed_flag = 0L
      )
      for (k in seq_along(rate_cols)) rec[[rate_cols[k]]] <- vals_vec[k]
      rows[[length(rows) + 1L]] <- as_tibble(rec)
      reached_total <- TRUE
      break
    }

    m <- str_match(ln, "^([A-Za-z&. -]+?)\\s+(<10|\\*|[0-9,]+)(?:\\s+(.*))?$")
    if (is.na(m[1, 1])) next

    c_raw <- str_squish(m[1, 2])
    a_raw <- str_squish(m[1, 3])
    r_str <- ifelse(is.na(m[1, 4]), "", str_squish(m[1, 4]))

    is_supp <- grepl("^<|\\*", a_raw)
    pop_val <- if (is_supp) NA_real_ else suppressWarnings(as.numeric(gsub(",", "", a_raw)))
    supp_val <- if (is_supp) 1L else 0L

    vals_vec <- rep(NA_real_, length(rate_cols))
    if (nzchar(r_str)) {
      pct_toks <- strsplit(r_str, "\\s+")[[1]]
      pct_vals <- suppressWarnings(as.numeric(gsub("%", "", pct_toks)))
      n_fill <- min(length(pct_vals), length(rate_cols))
      vals_vec[seq_len(n_fill)] <- pct_vals[seq_len(n_fill)]
    }

    c_clean <- c_raw %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_replace_all("&", "AND") %>%
      str_squish()

    geo_match <- mt_fips$geography[match(c_clean, mt_fips$county_clean)]
    if (is.na(geo_match)) {
      stop("Unmatched Montana county in PDF (", pdf_path, "): ", c_raw)
    }

    rec <- list(
      geography = geo_match,
      county_raw = c_raw,
      time = time_val,
      age = age_label,
      iis_pop = pop_val,
      suppressed_flag = supp_val
    )
    for (k in seq_along(rate_cols)) rec[[rate_cols[k]]] <- vals_vec[k]
    rows[[length(rows) + 1L]] <- as_tibble(rec)
  }

  if (!reached_total) stop("Did not reach 'Total Records Reviewed' row in ", pdf_path)
  bind_rows(rows)
}

# =============================================================================
# PART 1: Routine Childhood (24-35 Months) & Adolescent (13 Years) imMTrax PDFs
# =============================================================================
cat("Downloading Montana DPHHS imMTrax county routine immunization PDFs...\n")
pdf_24mo_url <- "https://dphhs.mt.gov/assets/publichealth/Immunization/2017/2020CountyCoverageBy24months.pdf"
pdf_13yr_url <- "https://dphhs.mt.gov/assets/publichealth/Immunization/2017/2020CountyCoverageBy13years.pdf"

pdf_24mo_path <- "raw/mt_immtrax_24mo_2020.pdf"
pdf_13yr_path <- "raw/mt_immtrax_13yr_2020.pdf"

r_24 <- httr::GET(pdf_24mo_url, httr::write_disk(pdf_24mo_path, overwrite = TRUE), httr_cfg, ua_hdr, httr::timeout(60))
httr::stop_for_status(r_24)

r_13 <- httr::GET(pdf_13yr_url, httr::write_disk(pdf_13yr_path, overwrite = TRUE), httr_cfg, ua_hdr, httr::timeout(60))
httr::stop_for_status(r_13)

cols_24mo <- c(
  "iis_7series_rate",
  "iis_dtap_rate",
  "iis_polio_rate",
  "iis_mmr_rate",
  "iis_hib_rate",
  "iis_hepb_rate",
  "iis_varicella_rate",
  "iis_pcv_rate"
)

cols_13yr <- c(
  "iis_adol_series_rate",
  "iis_tdap_rate",
  "iis_meningococcal_rate",
  "iis_hpv_rate",
  "iis_hpv_1dose_rate"
)

df_24mo <- parse_mt_immtrax_pdf(
  pdf_path = pdf_24mo_path,
  age_label = "24-35 Months",
  time_val = "2019-12-31",
  rate_cols = cols_24mo
)

df_13yr <- parse_mt_immtrax_pdf(
  pdf_path = pdf_13yr_path,
  age_label = "13 Years",
  time_val = "2019-12-31",
  rate_cols = cols_13yr
)

cat("  Parsed 24-35 Months rows:", nrow(df_24mo), "| 13 Years rows:", nrow(df_13yr), "\n")

data_routine <- bind_rows(df_24mo, df_13yr) %>%
  select(
    geography,
    time,
    age,
    iis_pop,
    suppressed_flag,
    all_of(cols_24mo),
    all_of(cols_13yr)
  ) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: COVID-19 imMTrax FeatureServer (Layer 0 County/State + Table 1 State)
# =============================================================================
cat("Fetching Montana COVID-19 imMTrax FeatureServer data...\n")
fs_base <- "https://services.arcgis.com/qnjIrwR8z5Izc0ij/arcgis/rest/services/Montana_COVID19_Vaccination_Data_Public_View/FeatureServer"

raw_covid_l0 <- fetch_arcgis_all(paste0(fs_base, "/0"))
raw_covid_t1 <- fetch_arcgis_all(paste0(fs_base, "/1"))

vroom::vroom_write(raw_covid_l0, "raw/mt_covid_county.csv.gz", delim = ",")
vroom::vroom_write(raw_covid_t1, "raw/mt_covid_state_history.csv.gz", delim = ",")
cat("  Layer 0 rows:", nrow(raw_covid_l0), "| Table 1 rows:", nrow(raw_covid_t1), "\n")

# Normalize Percent_Fully_Vax strictly to 0-100 scale
l0_rates_raw <- suppressWarnings(as.numeric(raw_covid_l0$Percent_Fully_Vax))
rate_mult <- if (max(l0_rates_raw, na.rm = TRUE) <= 1.0) 100 else 1

resp_l0 <- raw_covid_l0 %>%
  transmute(
    geography = case_when(
      !is.na(ALLFIPS) & nzchar(str_squish(as.character(ALLFIPS))) ~ str_squish(as.character(ALLFIPS)),
      toupper(str_squish(as.character(NAME))) == "MONTANA" ~ "30",
      TRUE ~ NA_character_
    ),
    time = as.character(as.Date(as.POSIXct(as.numeric(Date_Reported) / 1000, origin = "1970-01-01", tz = "UTC"))),
    iis_covid_pop = suppressWarnings(as.numeric(Eligible_Pop)),
    iis_covid_doses_count = suppressWarnings(as.numeric(Total_Doses_Admin)),
    iis_covid_1dose_count = suppressWarnings(as.numeric(Dose_1)),
    iis_covid_count = suppressWarnings(as.numeric(Fully_Vaxed)),
    iis_covid_rate = round(suppressWarnings(as.numeric(Percent_Fully_Vax)) * rate_mult, 2),
    iis_covid_booster_count = suppressWarnings(as.numeric(Bivalent_Booster))
  ) %>%
  filter(!is.na(geography), !is.na(time))

l0_state_dates <- unique(resp_l0$time[resp_l0$geography == "30"])
min_l0_date <- min(as.Date(resp_l0$time))

# Aggregate statewide daily/weekly series to month-end snapshots prior to Layer 0 snapshot
resp_t1 <- raw_covid_t1 %>%
  mutate(
    report_dt = as.Date(as.POSIXct(as.numeric(Report_Date) / 1000, origin = "1970-01-01", tz = "UTC"))
  ) %>%
  filter(!is.na(report_dt), report_dt < min_l0_date) %>%
  mutate(ym = format(report_dt, "%Y-%m")) %>%
  group_by(ym) %>%
  slice_max(order_by = report_dt, n = 1L, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    geography = "30",
    time = as.character(report_dt),
    iis_covid_pop = NA_real_,
    iis_covid_doses_count = suppressWarnings(as.numeric(Total_Doses_Administered)),
    iis_covid_1dose_count = NA_real_,
    iis_covid_count = suppressWarnings(as.numeric(Total_Montanans_Immunized)),
    iis_covid_rate = NA_real_,
    iis_covid_booster_count = NA_real_
  ) %>%
  filter(!(time %in% l0_state_dates))

data_respiratory <- bind_rows(resp_t1, resp_l0) %>%
  arrange(geography, time)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  routine_24mo_md5 = unname(tools::md5sum(pdf_24mo_path)),
  routine_13yr_md5 = unname(tools::md5sum(pdf_13yr_path)),
  covid_l0_rows = nrow(raw_covid_l0),
  covid_t1_rows = nrow(raw_covid_t1),
  covid_l0_hash = digest::digest(raw_covid_l0),
  covid_t1_hash = digest::digest(raw_covid_t1)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Montana imMTrax ingestion complete!\n")
