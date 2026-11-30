# =============================================================================
# New Mexico NMSIIS Immunization Data Ingestion
# Source: New Mexico Department of Health Immunization Program NMSIIS Data Reports (.pdf)
#   https://www.nmhealth.org/about/phd/idb/imp/data/
#   1. NMSIIS 0-18 Years 4:3:1:3:3:1:4 Series Coverage by County (2015-present)
#   2. NMSIIS 0-18 Years Influenza Coverage by County (2015-present)
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(pdftools)
library(xml2)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load New Mexico FIPS lookup (State = "35", 33 counties; normalize Dona Ana)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nm_fips <- all_fips %>%
  filter(state == "NM", nchar(geography) == 5) %>%
  mutate(
    county_clean = iconv(geography_name, to = "ASCII//TRANSLIT") %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Verified NMDOH NMSIIS report IDs + dynamic discovery from /about/phd/idb/imp/data/
series7_rpts <- c(
  "2015" = "2586", "2016" = "2585", "2017" = "2584", "2018" = "2583", "2019" = "2582",
  "2020" = "2581", "2021" = "2580", "2022" = "2736", "2023" = "2850", "2024" = "2976"
)
flu_rpts <- c(
  "2015" = "2593", "2016" = "2592", "2017" = "2591", "2018" = "2590", "2019" = "2589",
  "2020" = "2588", "2021" = "2587", "2022" = "2737", "2023" = "2851", "2024" = "2975"
)

# Dynamically discover any newer NMSIIS report IDs (2025+) posted on NMDOH /imp/data/
tryCatch({
  idx_r <- httr::GET("https://www.nmhealth.org/about/phd/idb/imp/data/", httr_cfg, httr::user_agent(ua_str), httr::timeout(30))
  if (httr::status_code(idx_r) == 200) {
    doc <- xml2::read_html(httr::content(idx_r, as = "text", encoding = "UTF-8"))
    a_nodes <- xml2::xml_find_all(doc, "//a[contains(@href, '/data/view/report/')]")
    for (an in a_nodes) {
      href <- xml2::xml_attr(an, "href")
      ltxt <- str_squish(xml2::xml_text(an))
      rid <- str_match(href, "/report/([0-9]+)")[, 2]
      yr_m <- str_extract(ltxt, "20[2-9][0-9]")
      if (!is.na(rid) && !is.na(yr_m)) {
        if (grepl("by County.*4[:.]3[:.]1", ltxt, ignore.case = TRUE)) series7_rpts[yr_m] <- rid
        else if (grepl("by County.*influenza", ltxt, ignore.case = TRUE)) flu_rpts[yr_m] <- rid
      }
    }
  }
}, error = function(e) NULL)

download_nm_pdf <- function(rid, prefix, yr) {
  dest <- sprintf("raw/nm_%s_%s_%s.pdf", prefix, yr, rid)
  if (!file.exists(dest) || file.info(dest)$size < 1000) {
    r <- tryCatch(httr::GET(sprintf("https://www.nmhealth.org/data/view/report/%s/", rid),
                            httr_cfg, httr::user_agent(ua_str),
                            httr::write_disk(dest, overwrite = TRUE), httr::timeout(45)),
                  error = function(e) NULL)
    if (is.null(r) || httr::status_code(r) != 200 || file.info(dest)$size < 1000) {
      if (file.exists(dest)) unlink(dest)
      return(NULL)
    }
  }
  dest
}

parse_nm_cov_pdf <- function(pdf_path) {
  txt <- paste(pdftools::pdf_text(pdf_path), collapse = "\n")
  lns <- str_squish(unlist(str_split(txt, "\n")))
  out <- list()
  for (ln in lns) {
    m <- str_match(ln, "^([A-Za-z .'\u00f1\u00d1*]+?)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9.]+)%?$")
    if (!is.na(m[1, 1])) {
      c_cl <- iconv(m[1, 2], to = "ASCII//TRANSLIT") %>%
        toupper() %>% str_remove("\\s+COUNTY$") %>% str_remove_all("[^A-Z0-9 ]") %>% str_squish()
      geo <- nm_fips$geography[match(c_cl, nm_fips$county_clean)]
      if (c_cl %in% c("NEW MEXICO", "STATE", "TOTAL", "STATEWIDE", "NM TOTAL")) geo <- "35"
      if (!is.na(geo)) {
        out[[length(out) + 1L]] <- tibble(
          geography = geo,
          pop = as.numeric(gsub(",", "", m[1, 3])),
          cnt = as.numeric(gsub(",", "", m[1, 4])),
          pct = as.numeric(m[1, 5])
        )
      }
    }
  }
  bind_rows(out)
}

# =============================================================================
# PART 1: NMSIIS 0-18 Years 4:3:1:3:3:1:4 Series Coverage (33 Counties + State)
# =============================================================================
cat("Downloading & parsing New Mexico NMSIIS 4:3:1:3:3:1:4 County PDFs (2015-present)...\n")
s7_list <- list()
for (yr in names(series7_rpts)) {
  pf <- download_nm_pdf(series7_rpts[[yr]], "7series", yr)
  if (!is.null(pf)) {
    df_p <- parse_nm_cov_pdf(pf)
    if (nrow(df_p) > 0) {
      if (!("35" %in% df_p$geography)) {
        st_r <- tibble(geography = "35", pop = sum(df_p$pop, na.rm = TRUE), cnt = sum(df_p$cnt, na.rm = TRUE)) %>%
          mutate(pct = round(cnt / pop * 100, 2))
        df_p <- bind_rows(df_p, st_r)
      }
      s7_list[[yr]] <- df_p %>%
        transmute(geography, time = sprintf("%s-01-01", yr), age = "0-18 Years",
                  iis_pop = pop, iis_7series_count = cnt, iis_7series_rate = pct)
    }
  }
}
data_routine <- bind_rows(s7_list) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: NMSIIS 0-18 Years Influenza Coverage (33 Counties + State)
# =============================================================================
cat("Downloading & parsing New Mexico NMSIIS Influenza County PDFs (2015-present)...\n")
flu_list <- list()
for (yr in names(flu_rpts)) {
  pf <- download_nm_pdf(flu_rpts[[yr]], "flu", yr)
  if (!is.null(pf)) {
    df_p <- parse_nm_cov_pdf(pf)
    if (nrow(df_p) > 0) {
      if (!("35" %in% df_p$geography)) {
        st_r <- tibble(geography = "35", pop = sum(df_p$pop, na.rm = TRUE), cnt = sum(df_p$cnt, na.rm = TRUE)) %>%
          mutate(pct = round(cnt / pop * 100, 2))
        df_p <- bind_rows(df_p, st_r)
      }
      flu_list[[yr]] <- df_p %>%
        transmute(geography, time = sprintf("%s-01-01", yr), age = "0-18 Years",
                  iis_flu_pop = pop, iis_flu_count = cnt, iis_flu_rate = pct)
    }
  }
}
data_resp <- bind_rows(flu_list) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(data_routine, data_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("New Mexico NMSIIS ingestion complete!\n")
