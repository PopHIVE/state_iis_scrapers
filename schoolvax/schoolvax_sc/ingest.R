# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_sc -> schoolvax/schoolvax_sc)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual South Carolina Department of Public Health (SC DPH) 45-Day Report of Schools with Required Immunization Certification aggregated by county, distinct from population-level SIMON IIS registry surveillance.
# =============================================================================
# South Carolina SC DPH 45-Day School Immunization Certification Report Ingestion
# Source: SC DPH 45-Day Report of Schools with Required Immunization Certification PDF
#   https://dph.sc.gov/sites/scdph/files/2026-03/45_Day_Report_25-26_20260310.pdf
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(pdftools)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load South Carolina FIPS lookup (State = "45", 46 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
sc_fips <- all_fips %>%
  filter(state == "SC", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

sc_county_names <- all_fips %>%
  filter(state == "SC", nchar(geography) == 5) %>%
  transmute(geography, nm = str_remove(geography_name, "\\s+County$"))

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Downloading South Carolina 45-Day School Immunization Report PDF...\n")
sch_pdf_url <- "https://dph.sc.gov/sites/scdph/files/2026-03/45_Day_Report_25-26_20260310.pdf"
sch_pdf_dest <- "raw/sc_45day_school_report.pdf"
r_sch <- httr::GET(sch_pdf_url, httr_cfg, httr::user_agent(ua_str),
                   httr::write_disk(sch_pdf_dest, overwrite = TRUE), httr::timeout(60))
httr::stop_for_status(r_sch)

sch_pages <- pdftools::pdf_text(sch_pdf_dest)
yr_m <- str_match(sch_pages[1], "(20[0-9]{2})-20[0-9]{2}\\s+School\\s+Year")
sch_time <- sprintf("%s-09-01", ifelse(!is.na(yr_m[1, 2]), yr_m[1, 2], "2025"))

cnty_alt <- paste(sc_county_names$nm[order(-nchar(sc_county_names$nm))], collapse = "|")
line_pat <- paste0(
  "^\\s*(?:Upstate|Midlands|Pee\\s*Dee|Low\\s*Countr[y]?)\\s+(", cnty_alt,
  ")\\s+(?:Public|Private)\\s+.+?\\s+([0-9,]+)\\s+(>?)\\s*([0-9.]+)%\\s*$"
)

sch_lines <- unlist(str_split(paste(sch_pages, collapse = "\n"), "\n"))
parsed_schools <- list()
for (ln in sch_lines) {
  ml <- str_match(ln, line_pat)
  if (!is.na(ml[1, 1])) {
    parsed_schools[[length(parsed_schools) + 1L]] <- tibble(
      cnty = toupper(str_squish(ml[1, 2])),
      enr  = as.numeric(gsub(",", "", ml[1, 3])),
      is_cens = nzchar(ml[1, 4]),
      pct  = as.numeric(ml[1, 5])
    )
  }
}
df_schools <- bind_rows(parsed_schools) %>%
  left_join(sc_fips, by = c("cnty" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(enr), enr > 0)

co_sch <- df_schools %>%
  group_by(geography) %>%
  summarise(
    enrollment = sum(enr, na.rm = TRUE),
    schoolvax_all_req_rate = round(weighted.mean(pct, enr, na.rm = TRUE), 2),
    suppressed_flag = as.integer(any(is_cens)),
    .groups = "drop"
  )

st_sch <- df_schools %>%
  summarise(
    geography = "45",
    enrollment = sum(enr, na.rm = TRUE),
    schoolvax_all_req_rate = round(weighted.mean(pct, enr, na.rm = TRUE), 2),
    suppressed_flag = as.integer(any(is_cens))
  )

data_school <- bind_rows(co_sch, st_sch) %>%
  mutate(time = sch_time, age = "K-12 Total") %>%
  relocate(geography, time, age, enrollment) %>%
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
cat("South Carolina 45-Day School Certification Report ingestion complete!\n")
