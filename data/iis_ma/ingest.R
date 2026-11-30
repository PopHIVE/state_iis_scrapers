# =============================================================================
# Massachusetts Immunization Information System (MIIS) Respiratory Ingestion
# Source: Massachusetts Department of Public Health (MDPH) — MIIS Respiratory Dashboard
# Page: https://www.mass.gov/info-details/immunizations-for-respiratory-diseases
# Notes:
#   - mass.gov uses Akamai Bot Manager TLS/JS checks on direct libcurl requests;
#     chromote (headless Chrome) fetches the official MDPH Excel workbook cleanly
#     both locally and on GitHub Actions (ubuntu-latest includes google-chrome).
#   - MDPH Childcare/Preschool, Kindergarten, & Grade 7 School Immunization Surveys
#     have been separated into schoolvax/schoolvax_ma.
# =============================================================================

library(dplyr)
library(tidyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# -----------------------------------------------------------------------------
# 1. Download MIIS Respiratory Excel workbook from mass.gov via chromote fetch()
# -----------------------------------------------------------------------------
b <- chromote::ChromoteSession$new()

b$Page$navigate("https://www.mass.gov/info-details/immunizations-for-respiratory-diseases")
Sys.sleep(5)

fetch_mass_doc <- function(rel_url, dest_path) {
  js <- sprintf("
    fetch('%s').then(r => {
      if (!r.ok) throw new Error('HTTP ' + r.status);
      return r.arrayBuffer();
    }).then(buf => {
      let bytes = new Uint8Array(buf);
      let chunk = 0x8000;
      let parts = [];
      for (let i = 0; i < bytes.length; i += chunk) {
        parts.push(String.fromCharCode.apply(null, bytes.subarray(i, i + chunk)));
      }
      return btoa(parts.join(''));
    })
  ", rel_url)
  res <- b$Runtime$evaluate(js, awaitPromise = TRUE, timeout = 60000)
  if (!is.null(res$exceptionDetails)) {
    stop("Failed to fetch ", rel_url, " from mass.gov")
  }
  raw_bytes <- jsonlite::base64_dec(res$result$value)
  writeBin(raw_bytes, dest_path)
  dest_path
}

fetch_mass_doc("/doc/immunizations-for-respiratory-diseases-dashboard-data/download",
               "raw/ma_respiratory_current.xlsx")

b$close()

raw_files <- c("raw/ma_respiratory_current.xlsx")
raw_state <- list(hashes = unname(tools::md5sum(raw_files)))

if (!identical(process$raw_state, raw_state) || !file.exists("standard/data.csv.gz")) {

  all_fips <- vroom::vroom("../../resources/all_fips.csv.gz",
                           show_col_types = FALSE,
                           col_types = list(geography = "c"))

  ma_county_fips <- all_fips %>%
    filter(nchar(geography) == 5, substr(geography, 1, 2) == "25") %>%
    select(geography, geography_name) %>%
    mutate(county_name = sub(" County$", "", geography_name))

  # ---------------------------------------------------------------------------
  # 2. Process MIIS Respiratory County + Statewide Data
  # ---------------------------------------------------------------------------
  cd <- readxl::read_excel("raw/ma_respiratory_current.xlsx", sheet = "County Data", col_types = "text")

  # Expand "Dukes and Nantucket" combined reporting region to Dukes (25007) and Nantucket (25019)
  cd_clean <- cd %>%
    filter(Group == "Total") %>%
    mutate(
      rate = suppressWarnings(as.numeric(gsub("[%,< ]", "", `Percent of people vaccinated`))),
      rate = ifelse(grepl("<", `Percent of people vaccinated`), NA_real_,
             ifelse(!is.na(rate) & rate <= 1.0001 & !grepl("%", `Percent of people vaccinated`),
                    round(rate * 100, 2), round(rate, 2))),
      pop  = suppressWarnings(as.numeric(gsub(",", "", `Population estimate`))),
      end_dt = suppressWarnings(as.Date(as.numeric(`End Date`), origin = "1899-12-30")),
      end_dt = ifelse(is.na(end_dt), as.character(as.Date(substr(`End Date`, 1, 10))), as.character(end_dt)),
      time = end_dt,
      col_name = case_when(
        grepl("influenza|flu", `Type of vaccine`, ignore.case = TRUE) ~ "iis_flu_rate",
        grepl("covid", `Type of vaccine`, ignore.case = TRUE)         ~ "iis_covid_rate",
        grepl("rsv", `Type of vaccine`, ignore.case = TRUE)           ~ "iis_rsv_rate",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(col_name), !is.na(time))

  cd_regular <- cd_clean %>%
    filter(County != "Dukes and Nantucket") %>%
    left_join(ma_county_fips, by = c("County" = "county_name"))

  cd_dn <- cd_clean %>%
    filter(County == "Dukes and Nantucket") %>%
    group_by(Season, time, col_name) %>%
    summarize(rate = mean(rate, na.rm = TRUE), pop = sum(pop, na.rm = TRUE), .groups = "drop")

  cd_dukes     <- cd_dn %>% mutate(geography = "25007")
  cd_nantucket <- cd_dn %>% mutate(geography = "25019")

  resp_state <- cd_clean %>%
    group_by(Season, time, col_name) %>%
    summarize(rate = round(weighted.mean(rate, pop, na.rm = TRUE), 2), .groups = "drop") %>%
    mutate(geography = "25")

  data_respiratory <- bind_rows(
    cd_regular %>% select(geography, time, season = Season, col_name, rate),
    cd_dukes %>% select(geography, time, season = Season, col_name, rate),
    cd_nantucket %>% select(geography, time, season = Season, col_name, rate),
    resp_state %>% select(geography, time, season = Season, col_name, rate)
  ) %>%
    filter(!is.na(geography), !is.na(time)) %>%
    group_by(geography, time, season, col_name) %>%
    summarize(rate = mean(rate, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = col_name, values_from = rate) %>%
    arrange(geography, time)

  vroom::vroom_write(data_respiratory, "standard/data.csv.gz", delim = ",")

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
