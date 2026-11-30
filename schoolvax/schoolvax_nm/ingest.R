# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_nm -> schoolvax/schoolvax_nm)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual New Mexico Department of Health Student Vaccine Exemption Certificates Reports by county (2012-present), using NM IBIS county child population age <=18 as the student exemption denominator, distinct from NMSIIS vaccination registry coverage.
# =============================================================================
# New Mexico NMDOH Annual Student Vaccine Exemption Certificates Ingestion
# Source: NMDOH Immunization Program Data Reports — Student Vaccine Exemptions (.pdf)
#   https://www.nmhealth.org/about/phd/idb/imp/data/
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

exemp_rpts <- c(
  "2012" = "2607", "2013" = "2606", "2014" = "2605", "2015" = "2604", "2016" = "2603",
  "2017" = "2602", "2018" = "2601", "2019" = "2600", "2020" = "2599", "2021" = "2598",
  "2022" = "2738", "2023" = "2855", "2024" = "2977"
)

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
      if (!is.na(rid) && !is.na(yr_m) && grepl("Exemptions.*by County", ltxt, ignore.case = TRUE)) {
        exemp_rpts[yr_m] <- rid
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

parse_nm_exemp_pdf <- function(pdf_path) {
  txt <- paste(pdftools::pdf_text(pdf_path), collapse = "\n")
  lns <- str_squish(unlist(str_split(txt, "\n")))
  out <- list()
  for (ln in lns) {
    # Columns: County | Exemptions | Population | Per 1,000 | Percent (%)
    m <- str_match(ln, "^([A-Za-z .'\u00f1\u00d1*]+?)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9.]+)\\s+([0-9.]+)%$")
    if (!is.na(m[1, 1])) {
      c_cl <- iconv(m[1, 2], to = "ASCII//TRANSLIT") %>%
        toupper() %>% str_remove("\\s+COUNTY$") %>% str_remove_all("[^A-Z0-9 ]") %>% str_squish()
      geo <- nm_fips$geography[match(c_cl, nm_fips$county_clean)]
      if (c_cl %in% c("NEW MEXICO", "STATE", "TOTAL", "STATEWIDE", "NM TOTAL")) geo <- "35"
      if (!is.na(geo)) {
        out[[length(out) + 1L]] <- tibble(
          geography = geo,
          cnt = as.numeric(gsub(",", "", m[1, 3])),
          pop = as.numeric(gsub(",", "", m[1, 4])),
          pct = as.numeric(m[1, 6])
        )
      }
    }
  }
  bind_rows(out)
}

cat("Downloading & parsing New Mexico Student Exemptions County PDFs (2012-present)...\n")
ex_list <- list()
for (yr in names(exemp_rpts)) {
  pf <- download_nm_pdf(exemp_rpts[[yr]], "exempt", yr)
  if (!is.null(pf)) {
    df_p <- parse_nm_exemp_pdf(pf)
    if (nrow(df_p) > 0) {
      if (!("35" %in% df_p$geography)) {
        st_r <- tibble(geography = "35", pop = sum(df_p$pop, na.rm = TRUE), cnt = sum(df_p$cnt, na.rm = TRUE)) %>%
          mutate(pct = round(cnt / pop * 100, 2))
        df_p <- bind_rows(df_p, st_r)
      }
      ex_list[[yr]] <- df_p %>%
        transmute(geography, time = sprintf("%s-09-01", yr), age = "Students (<=18 Years)",
                  enrollment = pop, schoolvax_total_exempt_count = cnt, schoolvax_total_exempt_rate = pct)
    }
  }
}
data_school <- bind_rows(ex_list) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(data_school),
  hash = digest::digest(data_school)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("New Mexico Student Vaccine Exemptions ingestion complete!\n")
