# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ma -> schoolvax/schoolvax_ma)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Massachusetts Department of Public Health (MDPH) Childcare/Preschool, Kindergarten, and Grade 7 School Immunization Surveys by county and statewide, distinct from population-level MIIS registry surveillance.
# =============================================================================
# Massachusetts MDPH School & Childcare Immunization Survey Ingestion
# Source: Massachusetts Department of Public Health (MDPH) — School Immunizations
# Page: https://www.mass.gov/info-details/school-immunizations
# Notes:
#   - mass.gov uses Akamai Bot Manager TLS/JS checks on direct libcurl requests;
#     chromote (headless Chrome) fetches the official MDPH Excel workbooks cleanly
#     both locally and on GitHub Actions (ubuntu-latest includes google-chrome).
# =============================================================================

library(dplyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# -----------------------------------------------------------------------------
# 1. Download School/Childcare Excel workbooks from mass.gov via chromote fetch()
# -----------------------------------------------------------------------------
b <- chromote::ChromoteSession$new()

b$Page$navigate("https://www.mass.gov/info-details/school-immunizations")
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

school_html <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
hrefs <- regmatches(school_html, gregexpr('/doc/[^"]+by-county[^"]*/download', school_html, ignore.case = TRUE))[[1]]
hrefs <- unique(hrefs)

find_doc <- function(pattern, fallback) {
  m <- grep(pattern, hrefs, ignore.case = TRUE, value = TRUE)
  if (length(m) > 0) m[1] else fallback
}

kinder_doc <- find_doc("kindergarten", "/doc/kindergarten-immunization-and-exemption-rates-by-county-2025-2026/download")
presch_doc <- find_doc("childcare|preschool", "/doc/childcarepreschool-immunization-and-exemption-rates-by-county-2025-2026/download")
grade7_doc <- find_doc("grade-7", "/doc/grade-7-immunization-and-exemption-rates-by-county-2025-2026/download")

fetch_mass_doc(kinder_doc, "raw/ma_kindergarten_county.xlsx")
fetch_mass_doc(presch_doc, "raw/ma_preschool_county.xlsx")
fetch_mass_doc(grade7_doc, "raw/ma_grade7_county.xlsx")

b$close()

raw_files <- c(
  "raw/ma_kindergarten_county.xlsx",
  "raw/ma_preschool_county.xlsx",
  "raw/ma_grade7_county.xlsx"
)
raw_state <- list(hashes = unname(tools::md5sum(raw_files)))

if (!identical(process$raw_state, raw_state) || !file.exists("standard/data.csv.gz")) {

  all_fips <- vroom::vroom("../../resources/all_fips.csv.gz",
                           show_col_types = FALSE,
                           col_types = list(geography = "c"))

  ma_county_fips <- all_fips %>%
    filter(nchar(geography) == 5, substr(geography, 1, 2) == "25") %>%
    select(geography, geography_name) %>%
    mutate(county_name = sub(" County$", "", geography_name))

  parse_ma_pct <- function(x) {
    s <- trimws(as.character(x))
    s_clean <- gsub("[%,]", "", s)
    val <- suppressWarnings(as.numeric(s_clean))
    ifelse(!is.na(val) & val <= 1.0001 & !grepl("%", s), round(val * 100, 2), round(val, 2))
  }

  extract_year_end <- function(doc_url) {
    m <- regmatches(doc_url, regexpr("20[0-9]{2}-20[0-9]{2}", doc_url))
    if (length(m) == 1 && nchar(m) == 9) {
      paste0(substr(m, 6, 9), "-06-30")
    } else {
      paste0(format(Sys.Date(), "%Y"), "-06-30")
    }
  }

  read_ma_school_county <- function(path, time_val, prefix, vax_patterns) {
    sh <- readxl::excel_sheets(path)
    data_sh <- sh[!grepl("note", sh, ignore.case = TRUE)][1]
    df <- readxl::read_excel(path, sheet = data_sh)
    names(df) <- gsub("[\\r\\n]+", " ", trimws(names(df)))

    county_col <- names(df)[1]
    col_map <- list()
    for (pat in names(vax_patterns)) {
      hit <- grep(pat, names(df), ignore.case = TRUE, value = TRUE, perl = TRUE)
      hit <- hit[!hit %in% names(col_map)]
      if (length(hit) > 0) {
        col_map[[hit[1]]] <- paste0("schoolvax_", prefix, "_", vax_patterns[[pat]], "_rate")
      }
    }

    out <- df %>%
      rename(county_raw = !!county_col) %>%
      mutate(county_clean = trimws(as.character(county_raw))) %>%
      filter(!is.na(county_clean), nchar(county_clean) > 0) %>%
      left_join(ma_county_fips, by = c("county_clean" = "county_name")) %>%
      mutate(
        geography = case_when(
          grepl("total|state|massachusetts", county_clean, ignore.case = TRUE) ~ "25",
          !is.na(geography) ~ geography,
          TRUE ~ NA_character_
        ),
        time = time_val
      ) %>%
      filter(!is.na(geography))

    for (src_c in names(col_map)) {
      out[[col_map[[src_c]]]] <- parse_ma_pct(out[[src_c]])
    }
    out %>% select(geography, time, all_of(unname(unlist(col_map))))
  }

  df_presch <- read_ma_school_county(
    "raw/ma_preschool_county.xlsx", extract_year_end(presch_doc), "infant",
    list("dtap" = "dtap", "polio" = "ipv", "mmr" = "mmr", "hib" = "hib",
         "hep\\s*b" = "hepb", "varicella" = "var", "series" = "series")
  )
  df_kinder <- read_ma_school_county(
    "raw/ma_kindergarten_county.xlsx", extract_year_end(kinder_doc), "child",
    list("dtap" = "dtap", "polio" = "ipv", "mmr" = "mmr",
         "hep\\s*b" = "hepb", "varicella" = "var", "series" = "series")
  )
  df_grade7 <- read_ma_school_county(
    "raw/ma_grade7_county.xlsx", extract_year_end(grade7_doc), "teen",
    list("tdap" = "tdap", "menacwy|mening" = "mcv4", "mmr" = "mmr",
         "hep\\s*b" = "hepb", "varicella" = "var", "series" = "series")
  )

  data_school <- df_presch %>%
    full_join(df_kinder, by = c("geography", "time")) %>%
    full_join(df_grade7, by = c("geography", "time")) %>%
    arrange(geography, time)

  vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
