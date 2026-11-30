# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ut -> schoolvax/schoolvax_ut)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual public, private, and parochial school immunization assessment collected jointly by Utah DHHS and USBE under Utah Code 53G-9-305(2)(b), distinct from USIIS registry data.
# =============================================================================
# Utah School Immunization Data Ingestion (Kindergarten & 7th Grade)
# Source: Utah Department of Health and Human Services (DHHS) Immunization Program
#   Kindergarten: https://immunize-training.at.utah.gov/captivate/UtahSchoolsData_Kinder_UpdatedApril2026_ADACompliant.html
#   7th Grade:    https://immunize-training.at.utah.gov/captivate/UtahSchoolsData_7thGrd_UpdatedApril2026_ADA-Compliant.html
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(xml2)
library(jsonlite)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Single-county Utah Local Health Districts map 1-to-1 to Utah 5-digit county FIPS;
# Statewide rows map to "49". Multi-county LHDs cannot be disaggregated without distortion.
ut_lhd_fips <- c(
  "DAVIS"                     = "49011",
  "SALT LAKE"                 = "49035",
  "SAN JUAN"                  = "49037",
  "SUMMIT"                    = "49043",
  "TOOELE"                    = "49045",
  "UTAH"                      = "49049",
  "WASATCH"                   = "49051",
  "STATE OF UTAH"             = "49",
  "STATE OF UTAH, ALL STUDENTS" = "49"
)

fetch_ut_html <- function(url, raw_path) {
  resp <- httr::GET(
    url,
    httr::config(ssl_verifypeer = FALSE),
    httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"),
    httr::timeout(60)
  )
  httr::stop_for_status(resp)
  html_txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  con <- gzfile(raw_path, "wt", encoding = "UTF-8")
  writeLines(html_txt, con)
  close(con)
  html_txt
}

extract_ut_cohort <- function(html_txt, grade_label) {
  doc <- xml2::read_html(html_txt)
  scripts <- xml2::xml_find_all(doc, "//script[@type='application/json' and @data-for]")
  widgets <- lapply(scripts, function(s) {
    jsonlite::fromJSON(xml2::xml_text(s), simplifyVector = FALSE)
  })

  # 1. Extract multi-year LHD + Statewide series ("adequately immunized" & "exemption")
  trend_adeq <- list()
  trend_ex <- list()
  enroll_state <- NULL
  latest_sy <- NULL

  for (w in widgets) {
    x <- w$x
    if (is.null(x) || is.null(x$data)) next
    title_txt <- tolower(paste(unlist(x$layout$title$text), collapse = " "))
    xticks <- unlist(x$layout$xaxis$ticktext)

    if (grepl("enrollment counts by school type and school year", title_txt) && length(xticks) > 0) {
      latest_sy <- tail(xticks, 1)
      for (tr in x$data) {
        if (identical(tr$name, "Total Students")) {
          yv <- as.numeric(unlist(tr$y))
          xv <- as.integer(unlist(tr$x))
          sy <- if (length(xv) == length(yv) && all(xv >= 1 & xv <= length(xticks))) xticks[xv] else xticks[seq_along(yv)]
          enroll_state <- tibble(
            school_year = sy,
            geography = "49",
            enrollment = yv
          )
        }
      }
    } else if (grepl("adequately immunized.*by local health district and school year", title_txt) && length(xticks) > 0) {
      latest_sy <- tail(xticks, 1)
      for (tr in x$data) {
        nm <- toupper(str_squish(as.character(tr$name)))
        if (nm %in% names(ut_lhd_fips)) {
          yv <- round(as.numeric(unlist(tr$y)), 2)
          xv <- as.integer(unlist(tr$x))
          sy <- if (length(xv) == length(yv) && all(xv >= 1 & xv <= length(xticks))) xticks[xv] else xticks[seq_along(yv)]
          trend_adeq[[length(trend_adeq) + 1L]] <- tibble(
            school_year = sy,
            geography = unname(ut_lhd_fips[nm]),
            schoolvax_all_req_rate = yv
          )
        }
      }
    } else if (grepl("exemption by local health district and school year", title_txt) && length(xticks) > 0) {
      for (tr in x$data) {
        nm <- toupper(str_squish(as.character(tr$name)))
        if (nm %in% names(ut_lhd_fips)) {
          yv <- round(as.numeric(unlist(tr$y)), 2)
          xv <- as.integer(unlist(tr$x))
          sy <- if (length(xv) == length(yv) && all(xv >= 1 & xv <= length(xticks))) xticks[xv] else xticks[seq_along(yv)]
          trend_ex[[length(trend_ex) + 1L]] <- tibble(
            school_year = sy,
            geography = unname(ut_lhd_fips[nm]),
            schoolvax_total_exempt_rate = yv
          )
        }
      }
    }
  }

  df_trend <- bind_rows(trend_adeq) %>%
    full_join(bind_rows(trend_ex), by = c("school_year", "geography"))
  if (!is.null(enroll_state)) {
    df_trend <- df_trend %>%
      left_join(enroll_state, by = c("school_year", "geography"))
  } else {
    df_trend$enrollment <- NA_real_
  }

  # 2. Extract latest-year antigen-specific DT::datatable
  df_antigen <- NULL
  for (w in widgets) {
    x <- w$x
    if (is.null(x) || is.null(x$container) || is.null(x$data)) next
    hdrs <- xml2::read_html(x$container) %>%
      xml2::xml_find_all("//th") %>%
      xml2::xml_text() %>%
      str_squish()
    if (any(grepl("^Health [Dd]istrict$", hdrs)) && any(hdrs == "TotalStudents")) {
      cols_list <- lapply(x$data, function(col) {
        as.character(lapply(col, function(v) ifelse(is.null(v) || length(v) == 0, NA_character_, as.character(v[[1]]))))
      })
      if (length(hdrs) == length(cols_list) + 1L && hdrs[1] == "") {
        hdrs <- hdrs[-1]
      }
      names(cols_list) <- make.unique(hdrs[seq_along(cols_list)])
      dt_df <- as_tibble(cols_list)
      names(dt_df)[1] <- "lhd"

      dt_clean <- dt_df %>%
        mutate(
          lhd_up = toupper(str_squish(as.character(lhd))),
          geography = unname(ut_lhd_fips[lhd_up]),
          school_year = latest_sy,
          enrollment_dt = suppressWarnings(as.numeric(TotalStudents))
        ) %>%
        filter(!is.na(geography))

      calc_vax_rate <- function(df, miss_pct_col) {
        if (miss_pct_col %in% names(df)) {
          round(100 - suppressWarnings(as.numeric(df[[miss_pct_col]])), 2)
        } else {
          rep(NA_real_, nrow(df))
        }
      }
      calc_vax_cnt <- function(df, miss_cnt_col) {
        if (miss_cnt_col %in% names(df)) {
          suppressWarnings(as.numeric(df$TotalStudents)) - suppressWarnings(as.numeric(df[[miss_cnt_col]]))
        } else {
          rep(NA_real_, nrow(df))
        }
      }

      df_antigen <- dt_clean %>%
        transmute(
          school_year,
          geography,
          enrollment_dt,
          schoolvax_dtap_rate          = calc_vax_rate(dt_clean, "per_DTaPMissing"),
          schoolvax_dtap_count         = calc_vax_cnt(dt_clean,  "DTaPMissing"),
          schoolvax_tdap_rate          = calc_vax_rate(dt_clean, "per_TdapMissing"),
          schoolvax_tdap_count         = calc_vax_cnt(dt_clean,  "TdapMissing"),
          schoolvax_polio_rate         = calc_vax_rate(dt_clean, "per_PolioMissing"),
          schoolvax_polio_count        = calc_vax_cnt(dt_clean,  "PolioMissing"),
          schoolvax_mmr_rate           = calc_vax_rate(dt_clean, "per_MMRMissing"),
          schoolvax_mmr_count          = calc_vax_cnt(dt_clean,  "MMRMissing"),
          schoolvax_hepa_rate          = calc_vax_rate(dt_clean, "per_HepAMissing"),
          schoolvax_hepa_count         = calc_vax_cnt(dt_clean,  "HepAMissing"),
          schoolvax_hepb_rate          = calc_vax_rate(dt_clean, "per_HepBMissing"),
          schoolvax_hepb_count         = calc_vax_cnt(dt_clean,  "HepBMissing"),
          schoolvax_varicella_rate     = calc_vax_rate(dt_clean, "per_VaricellaMissing"),
          schoolvax_varicella_count    = calc_vax_cnt(dt_clean,  "VaricellaMissing"),
          schoolvax_meningococcal_rate = calc_vax_rate(dt_clean, "per_MeningMissing"),
          schoolvax_meningococcal_count = calc_vax_cnt(dt_clean, "MeningMissing")
        )
    }
  }

  combined <- df_trend
  if (!is.null(df_antigen)) {
    combined <- combined %>%
      full_join(df_antigen, by = c("school_year", "geography")) %>%
      mutate(enrollment = coalesce(enrollment, enrollment_dt)) %>%
      select(-enrollment_dt)
  }

  combined %>%
    mutate(
      start_yr = suppressWarnings(as.integer(substr(school_year, 1, 4))),
      time = sprintf("%04d-09-01", start_yr),
      age = grade_label
    ) %>%
    filter(!is.na(geography), !is.na(start_yr)) %>%
    select(-school_year, -start_yr) %>%
    relocate(geography, time, age, enrollment)
}

cat("Fetching Utah Kindergarten & 7th Grade immunization HTML reports...\n")
k_url <- "https://immunize-training.at.utah.gov/captivate/UtahSchoolsData_Kinder_UpdatedApril2026_ADACompliant.html"
g7_url <- "https://immunize-training.at.utah.gov/captivate/UtahSchoolsData_7thGrd_UpdatedApril2026_ADA-Compliant.html"

k_html <- fetch_ut_html(k_url, "raw/ut_kindergarten.html.gz")
g7_html <- fetch_ut_html(g7_url, "raw/ut_grade7.html.gz")

df_k <- extract_ut_cohort(k_html, "Kindergarten")
df_g7 <- extract_ut_cohort(g7_html, "Grade 7")

data_ut <- bind_rows(df_k, df_g7) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_ut, "standard/data.csv.gz", delim = ",")
cat("Saved Utah standard/data.csv.gz:", nrow(data_ut), "rows x", ncol(data_ut), "cols\n")

raw_state <- list(
  k_hash = digest::digest(k_html),
  g7_hash = digest::digest(g7_html),
  rows = nrow(data_ut)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Utah ingestion complete!\n")
