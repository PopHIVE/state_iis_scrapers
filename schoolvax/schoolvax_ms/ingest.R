# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ms -> schoolvax/schoolvax_ms)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Kindergarten/K-12 school Certificate of Immunization Compliance (Form 121) and Exemption (Form 122) reports, distinct from population-level MIIX IIS registry surveillance.
# =============================================================================
# Mississippi MSDH School Immunization Compliance & Exemptions Ingestion
# Source: Mississippi State Department of Health School Immunizations Portal (Inertia.js JSON)
#   https://msdh.ms.gov/programs-services/public-health-services/immunizations/school-immunizations
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(xml2)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Mississippi FIPS lookup (State = "28", 82 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ms_fips <- all_fips %>%
  filter(state == "MS", nchar(geography) == 5) %>%
  mutate(
    county_key = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9]")
  ) %>%
  select(geography, county_key)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_ms_blocks <- function(url, raw_gz_path) {
  r <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(r)
  html_txt <- httr::content(r, as = "text", encoding = "UTF-8")
  gz_con <- gzfile(raw_gz_path, "wb")
  writeLines(html_txt, gz_con, useBytes = TRUE)
  close(gz_con)

  doc <- xml2::read_html(html_txt)
  dp_str <- xml2::xml_attr(xml2::xml_find_first(doc, "//*[@data-page]"), "data-page")
  pj <- jsonlite::fromJSON(dp_str, simplifyVector = FALSE)

  # Flatten all content nodes in order (tracking nearest heading + tables)
  items <- list()
  cur_h <- ""
  walk_node <- function(nd) {
    if (!is.list(nd)) return()
    tp <- nd$type
    if (!is.null(tp) && is.character(tp)) {
      if (grepl("^heading", tp) && !is.null(nd$props$content)) {
        cur_h <<- str_squish(gsub("<[^>]+>", "", as.character(nd$props$content)))
      } else if (tp == "table" && !is.null(nd$props$grid$cells)) {
        cells <- nd$props$grid$cells
        if (length(cells) >= 2) {
          hdr <- sapply(cells[[1]], function(x) str_squish(as.character(x)))
          rows <- lapply(cells[-1], function(rw) sapply(rw, function(x) str_squish(as.character(x))))
          mat <- do.call(rbind, rows)
          colnames(mat) <- make.unique(ifelse(nzchar(hdr), hdr, paste0("V", seq_along(hdr))))
          items[[length(items) + 1L]] <<- list(heading = cur_h, df = as_tibble(mat))
        }
      }
    }
    for (el in nd) if (is.list(el)) walk_node(el)
  }
  walk_node(pj)
  items
}

# Discover latest Compliance & Exemption report URLs from MSDH School Immunizations index
idx_url <- "https://msdh.ms.gov/programs-services/public-health-services/immunizations/school-immunizations"
idx_html <- tryCatch(httr::content(httr::GET(idx_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(30)), as = "text", encoding = "UTF-8"), error = function(e) "")

comp_m <- str_extract(idx_html, "/programs-services/public-health-services/immunizations/school-immunizations/mississippi-school-immunization-compliance-report-20[0-9]{2}-20[0-9]{2}")
exmp_m <- str_extract(idx_html, "/programs-services/public-health-services/immunizations/school-immunizations/mississippi-school-immunization-medical-and-religious-exemptions-report-20[0-9]{2}-20[0-9]{2}")

comp_url <- if (!is.na(comp_m)) paste0("https://msdh.ms.gov", comp_m) else "https://msdh.ms.gov/programs-services/public-health-services/immunizations/school-immunizations/mississippi-school-immunization-compliance-report-2025-2026"
exmp_url <- if (!is.na(exmp_m)) paste0("https://msdh.ms.gov", exmp_m) else "https://msdh.ms.gov/programs-services/public-health-services/immunizations/school-immunizations/mississippi-school-immunization-medical-and-religious-exemptions-report-2025-2026"

rpt_start_yr <- as.integer(str_extract(comp_url, "20[0-9]{2}"))
rpt_time_iso <- sprintf("%04d-09-01", ifelse(is.na(rpt_start_yr), 2025L, rpt_start_yr))

cat("Fetching Mississippi School Compliance & Exemptions Inertia JSON pages...\n")
comp_tbls <- fetch_ms_blocks(comp_url, "raw/ms_school_compliance.html.gz")
exmp_tbls <- fetch_ms_blocks(exmp_url, "raw/ms_school_exemptions.html.gz")

parse_pct <- function(x) suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))

# 1. Extract Compliance tables (County Kindergarten + Statewide K-12 & Kindergarten)
comp_rows <- list()
for (it in comp_tbls) {
  tb <- it$df
  hd <- it$heading
  nms <- names(tb)
  if ("County" %in% nms && "Kindergarten Compliance" %in% nms) {
    comp_rows[[length(comp_rows) + 1L]] <- tb %>%
      mutate(county_key = str_remove_all(toupper(County), "[^A-Z0-9]")) %>%
      left_join(ms_fips, by = "county_key") %>%
      filter(!is.na(geography)) %>%
      transmute(geography, time = rpt_time_iso, age = "Kindergarten",
                schoolvax_all_req_rate = parse_pct(`Kindergarten Compliance`))
  } else if ("Region" %in% nms) {
    st_rw <- tb %>% filter(toupper(Region) == "STATE")
    if (nrow(st_rw) > 0) {
      age_lbl <- if (grepl("Kindergarten", hd, ignore.case = TRUE)) "Kindergarten" else "K-12 Total"
      yr_cols <- nms[grepl("^20[0-9]{2}-20[0-9]{2}$", nms)]
      for (yc in yr_cols) {
        comp_rows[[length(comp_rows) + 1L]] <- tibble(
          geography = "28",
          time = sprintf("%s-09-01", substr(yc, 1, 4)),
          age = age_lbl,
          schoolvax_all_req_rate = parse_pct(st_rw[[yc]][1])
        )
      }
    }
  }
}

# 2. Extract Exemption tables (Statewide multi-year + 82-County 3-year regional tables)
med_rows <- list()
rel_rows <- list()

for (it in exmp_tbls) {
  tb <- it$df
  hd <- it$heading
  nms <- names(tb)
  is_med <- grepl("Medical", hd, ignore.case = TRUE) || any(grepl("Medical", nms, ignore.case = TRUE))
  is_rel <- grepl("Religious", hd, ignore.case = TRUE) || any(grepl("Religious", nms, ignore.case = TRUE))

  if ("School Year" %in% nms && "# of Medical Exemptions" %in% nms) {
    med_rows[[length(med_rows) + 1L]] <- tb %>%
      filter(grepl("^20[0-9]{2}", `School Year`)) %>%
      transmute(
        geography = "28",
        time = sprintf("%s-09-01", substr(`School Year`, 1, 4)),
        age = "K-12 Total",
        med_cnt = parse_pct(`# of Medical Exemptions`),
        med_supp = 0L
      )
  } else if ("Year" %in% nms && "Total Exemptions" %in% nms && is_rel) {
    rel_rows[[length(rel_rows) + 1L]] <- tb %>%
      filter(grepl("^20[0-9]{2}", Year)) %>%
      transmute(
        geography = "28",
        time = sprintf("%s-09-01", substr(Year, 1, 4)),
        age = "K-12 Total",
        rel_cnt = parse_pct(`Total Exemptions`),
        rel_supp = 0L
      )
  } else if ("County" %in% nms && any(grepl("20[0-9]{2}-20[0-9]{2}", nms))) {
    yr_cols <- nms[grepl("20[0-9]{2}-20[0-9]{2}", nms)]
    for (yc in yr_cols) {
      sy <- str_extract(yc, "20[0-9]{2}")
      sub_t <- tb %>%
        filter(nzchar(County)) %>%
        mutate(
          county_key = str_remove_all(toupper(County), "[^A-Z0-9]"),
          raw_v = str_squish(.data[[yc]]),
          is_supp = as.integer(grepl("-", raw_v)),
          cnt_v = ifelse(grepl("-", raw_v), NA_real_, parse_pct(raw_v))
        ) %>%
        left_join(ms_fips, by = "county_key") %>%
        filter(!is.na(geography))
      if (is_med) {
        med_rows[[length(med_rows) + 1L]] <- sub_t %>%
          transmute(geography, time = sprintf("%s-09-01", sy), age = "K-12 Total", med_cnt = cnt_v, med_supp = is_supp)
      } else if (is_rel) {
        rel_rows[[length(rel_rows) + 1L]] <- sub_t %>%
          transmute(geography, time = sprintf("%s-09-01", sy), age = "K-12 Total", rel_cnt = cnt_v, rel_supp = is_supp)
      }
    }
  }
}

df_comp <- bind_rows(comp_rows) %>%
  group_by(geography, time, age) %>%
  summarise(schoolvax_all_req_rate = first(na.omit(schoolvax_all_req_rate)), .groups = "drop")

df_med <- bind_rows(med_rows) %>%
  group_by(geography, time, age) %>%
  summarise(
    schoolvax_total_exempt_med_count = if (all(is.na(med_cnt))) NA_real_ else first(na.omit(med_cnt)),
    med_supp = max(med_supp, na.rm = TRUE),
    .groups = "drop"
  )

df_rel <- bind_rows(rel_rows) %>%
  group_by(geography, time, age) %>%
  summarise(
    schoolvax_total_exempt_rel_count = if (all(is.na(rel_cnt))) NA_real_ else first(na.omit(rel_cnt)),
    rel_supp = max(rel_supp, na.rm = TRUE),
    .groups = "drop"
  )

data_ms <- df_comp %>%
  full_join(df_med, by = c("geography", "time", "age")) %>%
  full_join(df_rel, by = c("geography", "time", "age")) %>%
  mutate(
    suppressed_flag = as.integer(coalesce(med_supp, 0L) == 1L | coalesce(rel_supp, 0L) == 1L)
  ) %>%
  select(geography, time, age, schoolvax_all_req_rate, schoolvax_total_exempt_med_count, schoolvax_total_exempt_rel_count, suppressed_flag) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_ms, "standard/data.csv.gz", delim = ",")
cat("Saved MS standard/data.csv.gz:", nrow(data_ms), "rows x", ncol(data_ms), "cols\n")

raw_state <- list(
  rows = nrow(data_ms),
  hash = digest::digest(data_ms)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Mississippi MSDH ingestion complete!\n")
