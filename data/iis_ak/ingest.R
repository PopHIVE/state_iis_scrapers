# =============================================================================
# Alaska VacTrAK & AK DOH Immunization Data Ingestion
# Source 1: Alaska DOH VacTrAK COVID-19 Borough & Statewide ArcGIS Hosted Tables
#   Boroughs: https://services1.arcgis.com/WzFsmainVTuD5KML/arcgis/rest/services/Vaccine_Data_A2__Vaccine_Administration_by_Borough_Hosted_Table/FeatureServer/0
#   Statewide: https://services1.arcgis.com/WzFsmainVTuD5KML/arcgis/rest/services/Vaccine_Data_B__Statwide_Vaccine_Administration_by_Date_Hosted_Table/FeatureServer/0
# Source 2: Alaska DOH Quarterly VacTrAK Vaccination Coverage Report PDFs
#   (childhood, kindergarten-age, adolescent, and adult antigens incl. MMR)
#   https://health.alaska.gov/media/4s3oy5tq/ak-vaccination-coverage-q32026_ada.pdf
#   plus back quarters (see ak_report_urls in PART 2)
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
# PART 2: VacTrAK Quarterly Vaccination Coverage Report PDFs
# =============================================================================
# The report (one per quarter) has four tables: 19-35 month childhood antigens
# and 7-vaccine series, 5-6 year (kindergarten-age) antigens and series,
# 13-17 year adolescent antigens and series, and adult Tdap/zoster/pneumococcal.
# Columns are the 7 public health regions, the previous quarter's statewide
# value (in most editions), and the current statewide value. Only the regions
# that are a single county-equivalent are kept: Anchorage (= Municipality of
# Anchorage, 02020) and Mat-Su (= Matanuska-Susitna Borough, 02170), plus
# statewide (02). Every report PDF is kept in raw/ so the series accumulates.
# Report URLs are not predictable and there is no listing page; add the new
# quarter's URL to ak_report_urls when Alaska DOH posts it.
ak_report_urls <- c(
  "https://health.alaska.gov/media/dozcjxuu/ak-vaccination-coverage.pdf",            # Q2 2024
  "https://health.alaska.gov/media/cocf0q3k/q3_2025_coverage.pdf",                   # Q3 2025
  "https://health.alaska.gov/media/zupbfy3i/vaccination-coverage-q42025.pdf",        # Q4 2025
  "https://health.alaska.gov/media/g4jitect/ak-vaccination-coverage-q12026.pdf",     # Q1 2026
  "https://health.alaska.gov/media/4s3oy5tq/ak-vaccination-coverage-q32026_ada.pdf"  # Q3 2026 (current)
)

ak_report_quarter <- function(pdf_path) {
  txt <- paste(pdftools::pdf_text(pdf_path), collapse = " ")
  qm <- str_match(txt, "Quarter\\s+([1-4]),\\s*(20[0-9]{2})")
  if (is.na(qm[1, 1])) return(NULL)
  as.integer(qm[1, 2:3])
}

# Parse one report into long rows (region, time, age, col, val, own).
# Uses word coordinates (pdftools::pdf_data): pdf_text() layout scrambles the
# row labels in some editions.
parse_ak_vactrak <- function(pdf_path) {
  txt <- paste(pdftools::pdf_text(pdf_path), collapse = " ")
  qy <- ak_report_quarter(pdf_path)
  if (is.null(qy)) return(NULL)
  q_ends <- c("03-31", "06-30", "09-30", "12-31")
  time_cur <- sprintf("%d-%s", qy[2], q_ends[qy[1]])
  pq <- if (qy[1] == 1) c(4L, qy[2] - 1L) else c(qy[1] - 1L, qy[2])
  time_prev <- sprintf("%d-%s", pq[2], q_ends[pq[1]])
  adult_50 <- grepl("Adults\\s*\\(50\\s*Yrs\\+?\\)", txt, ignore.case = TRUE)

  regions <- c("Anchorage", "Gulf Coast", "Interior", "Mat-Su", "Northern",
               "Southeast", "Southwest")
  lab_x_max <- 110  # row labels sit left of this x; values to the right
  out <- list()
  table_ctx <- NA_integer_
  for (p in pdftools::pdf_data(pdf_path)) {
    if (!nrow(p)) next
    p$is_num <- grepl("^[0-9]{1,3}$", p$text)
    ys <- sort(unique(p$y))
    grp <- cumsum(c(TRUE, diff(ys) > 4))  # words within 4 units = one line
    p$line <- grp[match(p$y, ys)]
    lab_lines <- lapply(split(p, p$line), function(l) {
      lw <- l[l$x < lab_x_max, ]
      lw <- lw[order(lw$x), ]
      nv <- l$is_num & l$x >= lab_x_max
      list(y = mean(l$y), label = paste(lw$text, collapse = " "),
           vals = as.numeric(l$text[nv][order(l$x[nv])]))
    })
    for (ln in lab_lines) {
      lab <- str_squish(ln$label)
      if (grepl("^Childhood Series", lab)) table_ctx <- 1L
      if (grepl("^Kindergarten Series", lab)) table_ctx <- 2L
      if (grepl("^Adolescent Series", lab)) table_ctx <- 3L
      if (!(length(ln$vals) %in% c(8, 9))) next
      if (!nzchar(lab) || grepl("^[0-9]+-[0-9]+ (Months|years|Years)$", lab)) {
        # series rows: the label is on the lines just above/below the values
        near <- vapply(lab_lines, function(o) abs(o$y - ln$y) <= 14 && nzchar(o$label), logical(1))
        lab <- str_squish(paste(vapply(lab_lines[near], `[[`, "", "label"), collapse = " "))
        if (grepl("Childhood Series", lab)) table_ctx <- 1L
        if (grepl("Kindergarten Series", lab)) table_ctx <- 2L
        if (grepl("Adolescent Series", lab)) table_ctx <- 3L
      }
      out[[length(out) + 1]] <- tibble(
        label = lab, table = table_ctx,
        region = c(regions, if (length(ln$vals) == 9) "Alaska_prev", "Alaska"),
        val = ln$vals
      )
    }
  }
  if (!length(out)) return(NULL)
  d <- bind_rows(out) %>%
    mutate(own = region != "Alaska_prev",
           time = ifelse(own, time_cur, time_prev),
           region = ifelse(own, region, "Alaska"))

  map_row <- function(label, table) {
    l <- str_squish(gsub("\u2265", "", label))  # newer editions prefix ">="
    adult_age <- case_when(
      grepl("65", l) ~ "65+ Years",
      grepl("50", l) ~ "50+ Years",
      grepl("18", l) ~ "18+ Years",
      adult_50 ~ "50+ Years",
      TRUE ~ NA_character_
    )
    case_when(
      grepl("Childhood Series", l) ~ "19-35 Months|iis_7series_rate",
      grepl("Kindergarten Series", l) ~ "5-6 Years|iis_kindergarten_series_rate",
      grepl("Adolescent Series", l) ~ "13-17 Years|iis_adol_series_rate",
      grepl("^4 DTaP", l) ~ "19-35 Months|iis_dtap_rate",
      grepl("^5 DTaP", l) ~ "5-6 Years|iis_dtap_5dose_rate",
      grepl("^3 HIB", l, ignore.case = TRUE) ~ "19-35 Months|iis_hib_rate",
      grepl("^3 Polio", l) & table == 1 ~ "19-35 Months|iis_polio_rate",
      grepl("^3 Polio", l) & table == 2 ~ "5-6 Years|iis_polio_rate",
      grepl("^3 Hep ?-?B", l) & table == 1 ~ "19-35 Months|iis_hepb_rate",
      grepl("^3 Hep ?-?B", l) & table == 2 ~ "5-6 Years|iis_hepb_rate",
      grepl("^1 MMR", l) ~ "19-35 Months|iis_mmr_rate",
      grepl("^2 MMR", l) ~ "5-6 Years|iis_mmr_2dose_rate",
      grepl("^1 Varicella", l) ~ "19-35 Months|iis_varicella_rate",
      grepl("^2 Varicella", l) ~ "5-6 Years|iis_varicella_2dose_rate",
      grepl("^4 PCV", l) ~ "19-35 Months|iis_pcv_rate",
      grepl("^2 Hep ?-?A", l) ~ "5-6 Years|iis_hepa_2dose_rate",
      grepl("^1 Tdap/Td$", l) ~ "13-17 Years|iis_tdap_rate",
      grepl("^1 Tdap \\(", l) & grepl("18", l) ~ "18+ Years|iis_tdap_rate",
      grepl("^2 HPV", l) ~ "13-17 Years|iis_hpv_2dose_rate",
      grepl("^1 HPV", l) ~ "13-17 Years|iis_hpv_1dose_rate",
      grepl("^1 MenACWY", l) ~ "13-17 Years|iis_meningococcal_rate",
      grepl("^1 Zoster", l) & !is.na(adult_age) ~ paste0(adult_age, "|iis_zoster_rate"),
      grepl("^1 Pneumo", l) & !is.na(adult_age) ~ paste0(adult_age, "|iis_pneumococcal_rate"),
      TRUE ~ NA_character_
    )
  }
  d$key <- map_row(d$label, d$table)
  unm <- unique(d$label[is.na(d$key)])
  if (length(unm)) warning(basename(pdf_path), ": unmapped rows dropped: ", paste(unm, collapse = "; "))
  d %>%
    filter(!is.na(key)) %>%
    mutate(age = sub("\\|.*", "", key), col = sub(".*\\|", "", key)) %>%
    select(region, time, age, col, val, own)
}

cat("Downloading Alaska VacTrAK Quarterly Vaccination Coverage reports...\n")
for (u in ak_report_urls) {
  tmp <- tempfile(fileext = ".pdf")
  rp <- tryCatch(httr::RETRY("GET", u, httr_cfg, httr::user_agent(ua_str),
                             httr::write_disk(tmp, overwrite = TRUE), httr::timeout(60),
                             times = 3, pause_base = 5, quiet = TRUE),
                 error = function(e) NULL)
  if (is.null(rp) || httr::status_code(rp) != 200) {
    warning("Alaska coverage report not available: ", u)
    next
  }
  qy <- tryCatch(ak_report_quarter(tmp), error = function(e) NULL)
  if (is.null(qy)) {
    warning("Could not read the report quarter: ", u)
    next
  }
  file.copy(tmp, sprintf("raw/ak_vactrak_q%d_%d.pdf", qy[1], qy[2]), overwrite = TRUE)
}

ak_pdfs <- list.files("raw", pattern = "^ak_vactrak_q[1-4]_20[0-9]{2}\\.pdf$", full.names = TRUE)
ak_pdfs <- ak_pdfs[order(sub(".*_q([1-4])_(20[0-9]{2})\\.pdf$", "\\2\\1", ak_pdfs))]  # oldest first
routine_raw_state <- as.list(tools::md5sum(ak_pdfs))
if (!identical(process$routine_raw_state, routine_raw_state)) {
  ak_region_fips <- c("Alaska" = "02", "Anchorage" = "02020", "Mat-Su" = "02170")
  data_routine <- bind_rows(lapply(rev(ak_pdfs), parse_ak_vactrak)) %>%
    filter(region %in% names(ak_region_fips)) %>%
    mutate(geography = unname(ak_region_fips[region])) %>%
    # a report's own quarter wins over the next report's "previous quarter"
    # column; rev() above puts the newest report first among ties
    arrange(desc(own)) %>%
    distinct(geography, time, age, col, .keep_all = TRUE) %>%
    select(geography, time, age, col, val) %>%
    pivot_wider(names_from = col, values_from = val) %>%
    arrange(geography, time, age)
  vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
  cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")
  process$routine_raw_state <- routine_raw_state
  dcf::dcf_process_record(updated = process)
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
