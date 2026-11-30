# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_hi -> schoolvax/schoolvax_hi)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Form EPI 12B public and private school self-reported compliance and exemption summaries, distinct from the Hawaii Immunization Registry (HIR).
# =============================================================================
# Hawaii HDOH School Immunization & Examination Requirements Report Ingestion
# Source: Hawaii Department of Health Disease Outbreak Control Division (.xlsx)
#   https://health.hawaii.gov/docd/resources/reports/school-health-requirements-reports/
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(readxl)
library(xml2)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Hawaii FIPS: State = "15", Hawaii = "15001", Honolulu = "15003", Kalawao = "15005", Kauai = "15007", Maui = "15009"
map_hi_county <- function(x) {
  c_up <- toupper(str_squish(as.character(x)))
  case_when(
    grepl("^HAWAII COUNTY", c_up)   ~ "15001",
    grepl("^HONOLULU COUNTY", c_up) ~ "15003",
    grepl("^KAUAI COUNTY", c_up)    ~ "15007",
    grepl("^MAUI COUNTY", c_up)     ~ "15009",
    grepl("^HAWAII STATE", c_up)    ~ "15",
    TRUE ~ NA_character_
  )
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Discover all xlsx links on HDOH School Health Requirements Reports page + verified URLs
idx_url <- "https://health.hawaii.gov/docd/resources/reports/school-health-requirements-reports/"
idx_html <- tryCatch(httr::content(httr::GET(idx_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(30)), as = "text", encoding = "UTF-8"), error = function(e) "")
dyn_links <- if (nzchar(idx_html)) {
  hrefs <- xml2::xml_attr(xml2::xml_find_all(xml2::read_html(idx_html), "//a[@href]"), "href")
  hrefs[grepl("Immunization.*\\.xlsx$", hrefs, ignore.case = TRUE)]
} else character()

known_urls <- unique(c(
  dyn_links,
  "https://health.hawaii.gov/docd/files/2026/11/Immunization_Examination_Req_Report_for_School_Year_25_26.xlsx",
  "https://health.hawaii.gov/docd/files/2025/10/Immunization_Examination_Req_Report_for_School_Year_24_25.xlsx"
))

scale_pct_vec <- function(vec) {
  v <- suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(vec))))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

cat("Downloading Hawaii HDOH School Immunization Excel workbooks...\n")
hi_rows <- list()

for (u in known_urls) {
  ym <- str_match(basename(u), "([0-9]{2})[_-]([0-9]{2})\\.xlsx$")
  if (is.na(ym[1, 1])) next
  start_yr <- 2000L + as.integer(ym[1, 2])
  dt_iso <- sprintf("%04d-09-01", start_yr)
  dest_f <- sprintf("raw/hi_school_%04d.xlsx", start_yr)

  r <- tryCatch(httr::GET(u, httr_cfg, httr::user_agent(ua_str),
                          httr::write_disk(dest_f, overwrite = TRUE), httr::timeout(60)),
                error = function(e) NULL)
  if (is.null(r) || httr::status_code(r) != 200 || file.info(dest_f)$size < 2000) {
    if (file.exists(dest_f)) unlink(dest_f)
    next
  }

  sh <- suppressMessages(readxl::read_excel(dest_f, col_names = FALSE, col_types = "text"))
  hdr_i <- which(grepl("School Name", as.character(sh[[1]]), ignore.case = TRUE))[1]
  if (is.na(hdr_i)) next

  # Summary rows appear at top (before the individual school list) with "(K-12)", "(K)", "(7)"
  dat <- sh[(hdr_i + 1L):min(hdr_i + 25L, nrow(sh)), 1:9]
  names(dat) <- c("SchoolName", "County", "SchoolType", "Enrollment", "RelEx", "MedEx", "NoRec", "MissingImm", "NotUTD")

  dat_sum <- dat %>%
    mutate(
      geography = map_hi_county(SchoolName),
      age = case_when(
        grepl("\\(K-12\\)", SchoolName, ignore.case = TRUE) ~ "K-12 Total",
        grepl("\\(K\\)", SchoolName, ignore.case = TRUE)    ~ "Kindergarten",
        grepl("\\(7\\)", SchoolName, ignore.case = TRUE)    ~ "Grade 7",
        TRUE ~ NA_character_
      ),
      enrollment = suppressWarnings(as.numeric(Enrollment))
    ) %>%
    filter(!is.na(geography), !is.na(age), !is.na(enrollment))

  if (nrow(dat_sum) > 0) {
    # Determine whether this workbook stores percentages on 0-1 or 0-100 scale
    test_vals <- suppressWarnings(as.numeric(c(dat_sum$RelEx, dat_sum$NotUTD)))
    mult <- if (max(test_vals, na.rm = TRUE) <= 1.05) 100 else 1

    hi_rows[[as.character(start_yr)]] <- dat_sum %>%
      mutate(
        time = dt_iso,
        schoolvax_total_exempt_rel_rate = round(suppressWarnings(as.numeric(RelEx)) * mult, 2),
        schoolvax_total_exempt_med_rate = round(suppressWarnings(as.numeric(MedEx)) * mult, 2),
        schoolvax_total_exempt_rate     = round(schoolvax_total_exempt_rel_rate + schoolvax_total_exempt_med_rate, 2),
        not_utd_pct               = round(suppressWarnings(as.numeric(NotUTD)) * mult, 2),
        schoolvax_all_req_rate          = round(pmax(0, 100 - not_utd_pct), 2)
      ) %>%
      select(geography, time, age, enrollment, schoolvax_all_req_rate,
             schoolvax_total_exempt_med_rate, schoolvax_total_exempt_rel_rate, schoolvax_total_exempt_rate)
  }
}

data_hi <- bind_rows(hi_rows) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time, age)

vroom::vroom_write(data_hi, "standard/data.csv.gz", delim = ",")
cat("Saved HI standard/data.csv.gz:", nrow(data_hi), "rows x", ncol(data_hi), "cols\n")

raw_state <- list(
  rows = nrow(data_hi),
  hash = digest::digest(data_hi)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Hawaii HDOH ingestion complete!\n")
