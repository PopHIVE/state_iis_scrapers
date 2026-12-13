# =============================================================================
# New York State IIS Data Ingestion
# Source: NYSIIS via health.data.ny.gov (Socrata)
# https://coronavirus.health.ny.gov/
#   covid-19-and-influenza-vaccination-data
# Note: Excludes NYC (separate IIS)
# Source 2: NYSDOH county MMR vaccination rates (NYSIIS) -> data_mmr.csv.gz
# =============================================================================

library(dplyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# -----------------------------------------------------------------------------
# 1. Download raw data via Socrata API
# -----------------------------------------------------------------------------
# Dataset xrhr-cy84: current season COVID + Flu doses
api_url <- paste0(
  "https://health.data.ny.gov/resource/xrhr-cy84.csv",
  "?$limit=50000"
)

resp <- httr::GET(
  api_url,
  httr::user_agent(
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"
  ),
  httr::timeout(120)
)
con <- gzfile("raw/xrhr-cy84.csv.gz", "wb")
writeBin(httr::content(resp, "raw"), con)
close(con)

raw_state <- list(
  hash = tools::md5sum("raw/xrhr-cy84.csv.gz")
)

if (!identical(process$raw_state, raw_state)) {

  # -----------------------------------------------------------
  # 2. Load FIPS lookup for NY counties
  # -----------------------------------------------------------
  all_fips <- vroom::vroom(
    "../../resources/all_fips.csv.gz",
    show_col_types = FALSE,
    col_types = list(geography = "c")
  )

  ny_county_fips <- all_fips %>%
    filter(
      nchar(geography) == 5,
      substr(geography, 1, 2) == "36"
    ) %>%
    select(geography, geography_name) %>%
    mutate(
      county_name = sub(" County$", "", geography_name)
    )

  # -----------------------------------------------------------
  # 3. Read and transform
  # -----------------------------------------------------------
  data_raw <- vroom::vroom(
    "raw/xrhr-cy84.csv.gz",
    show_col_types = FALSE
  )

  data_standard <- data_raw %>%
    mutate(
      # Parse week_ending (ISO timestamp)
      time = format(
        as.Date(
          substr(week_ending, 1, 10),
          "%Y-%m-%d"
        ),
        "%Y-%m-%d"
      ),
      county_name = geography_description,
      iis_covid_dose_count = as.numeric(
        covid_19_dose_count
      ),
      iis_flu_dose_count = as.numeric(
        influenza_dose_count
      )
    ) %>%
    left_join(
      ny_county_fips,
      by = "county_name"
    ) %>%
    mutate(
      geography = case_when(
        toupper(county_name) == "NEW YORK STATE" |
          geography_level == "State" ~ "36",
        !is.na(geography) ~ geography,
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(geography)) %>%
    select(
      geography, time,
      iis_covid_dose_count, iis_flu_dose_count
    )

  # -----------------------------------------------------------
  # 4. Write standardized output
  # -----------------------------------------------------------
  vroom::vroom_write(
    data_standard,
    "standard/data.csv.gz",
    delim = ","
  )

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}

# =============================================================================
# Source 2: NYSDOH "About New York State MMR Vaccination Rates" (NYSIIS)
# https://www.health.ny.gov/diseases/communicable/measles/vaccine/
#   -> standard/data_mmr.csv.gz
# County table of children aged 24-35 months with 1 MMR dose by age 2, as of
# a reference date (January 1 each year), excluding New York City (which
# uses the Citywide Immunization Registry; see iis_nyc). NYSDOH replaces the
# page with each new edition, so each edition is kept in raw/ under its
# reference date. The 2024-01-01 and 2025-01-01 editions were retrieved from
# the Internet Archive (web.archive.org captures of 2024-07-21 and 2025-10-31).
# =============================================================================
mmr_url <- "https://www.health.ny.gov/diseases/communicable/measles/vaccine/"
mmr_resp <- tryCatch(
  httr::GET(
    mmr_url,
    httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"),
    httr::timeout(60)
  ),
  error = function(e) NULL
)
if (!is.null(mmr_resp) && httr::status_code(mmr_resp) == 200) {
  mmr_html <- httr::content(mmr_resp, as = "text", encoding = "UTF-8")
  ref_txt <- stringr::str_match(
    mmr_html, "data as of ([A-Za-z]+ [0-9]{1,2}, [0-9]{4})"
  )[, 2]
  ref_date <- as.Date(ref_txt, "%B %d, %Y")
  if (!is.na(ref_date)) {
    con <- gzfile(sprintf("raw/ny_mmr_rates_%s.html.gz", ref_date), "w")
    writeLines(mmr_html, con, useBytes = TRUE)
    close(con)
  } else {
    warning("NYSDOH MMR page: reference date not found; page not stored")
  }
} else {
  warning("NYSDOH MMR page download failed; using stored editions")
}

mmr_files <- sort(list.files(
  "raw", "^ny_mmr_rates_[0-9-]+\\.html\\.gz$", full.names = TRUE
))
mmr_raw_state <- list(hashes = unname(tools::md5sum(mmr_files)))

if (length(mmr_files) && !identical(process$mmr_raw_state, mmr_raw_state)) {
  ny_fips <- vroom::vroom(
    "../../resources/all_fips.csv.gz", show_col_types = FALSE,
    col_types = list(geography = "c")
  ) %>%
    filter(nchar(geography) == 5, substr(geography, 1, 2) == "36") %>%
    transmute(geography, county_key = toupper(sub(" County$", "", geography_name)))

  data_mmr <- bind_rows(lapply(mmr_files, function(f) {
    ref <- stringr::str_match(basename(f), "([0-9]{4}-[0-9]{2}-[0-9]{2})")[, 2]
    tab <- rvest::html_table(
      rvest::html_element(xml2::read_html(gzfile(f)), "table")
    )
    names(tab) <- c("county", "rate")
    tab %>%
      mutate(time = ref, county = stringr::str_squish(county))
  })) %>%
    # "Statewide" is New York State excluding NYC: no FIPS code represents it
    filter(!toupper(county) %in% c("STATEWIDE", "TOTAL")) %>%
    mutate(
      county_key = toupper(county),
      iis_mmr_rate = suppressWarnings(as.numeric(sub("%", "", rate, fixed = TRUE)))
    ) %>%
    left_join(ny_fips, by = "county_key")

  bad_cty <- unique(data_mmr$county[is.na(data_mmr$geography)])
  if (length(bad_cty)) {
    warning("Unmatched NY counties dropped: ", paste(bad_cty, collapse = ", "))
  }

  data_mmr <- data_mmr %>%
    filter(!is.na(geography)) %>%
    transmute(geography, time, age = "24-35 Months", iis_mmr_rate) %>%
    arrange(time, geography)

  vroom::vroom_write(data_mmr, "standard/data_mmr.csv.gz", delim = ",")

  process$mmr_raw_state <- mmr_raw_state
  dcf::dcf_process_record(updated = process)
}
