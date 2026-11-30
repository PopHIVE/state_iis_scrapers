# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_de -> schoolvax/schoolvax_de)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Delaware Division of Public Health (DPH) Kindergarten School Immunization Survey reporting statewide compliance and medical/religious exemption rates, distinct from population-level DelVAX IIS registry data.
# =============================================================================
# Delaware DPH Kindergarten Immunization Survey PDF Ingestion
# Source: Delaware DPH Kindergarten Immunization & Exemption Survey PDF
#   https://dhss.delaware.gov/wp-content/uploads/sites/12/dph/pdf/School_Survey_Exemption_Rates.pdf
# =============================================================================

library(dplyr)
library(httr)
library(pdftools)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Downloading Delaware DPH Kindergarten Exemption & Coverage PDF...\n")
ex_pdf_url <- "https://dhss.delaware.gov/wp-content/uploads/sites/12/dph/pdf/School_Survey_Exemption_Rates.pdf"
ex_pdf_dest <- "raw/de_school_survey_exemption_rates.pdf"

dl_ok <- tryCatch({
  tmp_pdf <- tempfile(fileext = ".pdf")
  r_pdf <- httr::GET(ex_pdf_url, httr_cfg, httr::user_agent(ua_str),
                     httr::write_disk(tmp_pdf, overwrite = TRUE), httr::timeout(45))
  if (httr::status_code(r_pdf) == 200 && file.exists(tmp_pdf) && file.info(tmp_pdf)$size > 1000) {
    file.copy(tmp_pdf, ex_pdf_dest, overwrite = TRUE)
    unlink(tmp_pdf)
    TRUE
  } else {
    if (file.exists(tmp_pdf)) unlink(tmp_pdf)
    FALSE
  }
}, error = function(e) FALSE)

if (!dl_ok && !file.exists(ex_pdf_dest)) {
  stop("Failed to download Delaware DPH School Survey PDF and no cached file exists at ", ex_pdf_dest)
}

# Parse horizontal stacked-bar rows:
#   <SchoolYear> <Fully Immunized %> <Medical Exemption %> <Religious Exemption %> <Out of Compliance %>
txt <- paste(pdftools::pdf_text(ex_pdf_dest), collapse = "\n")
lines <- str_squish(unlist(str_split(txt, "\n")))
lines <- lines[nzchar(lines)]

row_pat <- "^(20[0-9]{2}-[0-9]{2})\\s+([0-9]+\\.?[0-9]*)%\\s+([0-9]+\\.?[0-9]*)%\\s+([0-9]+\\.?[0-9]*)%\\s+([0-9]+\\.?[0-9]*)%$"
matched_rows <- list()
for (ln in lines) {
  m <- str_match(ln, row_pat)
  if (!is.na(m[1, 1])) {
    yr_lbl <- m[1, 2]
    full_r <- as.numeric(m[1, 3])
    med_r  <- as.numeric(m[1, 4])
    rel_r  <- as.numeric(m[1, 5])
    nonc_r <- as.numeric(m[1, 6])
    matched_rows[[length(matched_rows) + 1L]] <- tibble(
      geography = "10",
      time = sprintf("%s-09-01", substr(yr_lbl, 1, 4)),
      age = "Kindergarten",
      schoolvax_all_req_rate          = full_r,
      schoolvax_total_exempt_med_rate = med_r,
      schoolvax_total_exempt_rel_rate = rel_r,
      schoolvax_total_exempt_rate     = round(med_r + rel_r, 2),
      schoolvax_noncompliant_rate     = nonc_r
    )
  }
}

# Fallback if a different Poppler version splits tokens onto separate lines
if (length(matched_rows) == 0) {
  yrs_found <- lines[grepl("^20[0-9]{2}-[0-9]{2}$", lines)]
  pct_lines <- lines[grepl("^[0-9]+\\.[0-9]+%$", lines)]
  n_yr <- length(yrs_found)
  if (n_yr >= 5 && length(pct_lines) >= 4 * n_yr) {
    vals_num <- as.numeric(str_remove(pct_lines[1:(4 * n_yr)], "%"))
    matched_rows[[1L]] <- tibble(
      geography = "10",
      time = sprintf("%s-09-01", substr(yrs_found, 1, 4)),
      age = "Kindergarten",
      schoolvax_all_req_rate          = vals_num[1:n_yr],
      schoolvax_total_exempt_med_rate = vals_num[(n_yr + 1):(2 * n_yr)],
      schoolvax_total_exempt_rel_rate = vals_num[(2 * n_yr + 1):(3 * n_yr)],
      schoolvax_noncompliant_rate     = vals_num[(3 * n_yr + 1):(4 * n_yr)]
    ) %>%
      mutate(schoolvax_total_exempt_rate = round(schoolvax_total_exempt_med_rate + schoolvax_total_exempt_rel_rate, 2))
  }
}

data_school <- bind_rows(matched_rows) %>%
  select(
    geography, time, age,
    schoolvax_all_req_rate,
    schoolvax_total_exempt_med_rate,
    schoolvax_total_exempt_rel_rate,
    schoolvax_total_exempt_rate,
    schoolvax_noncompliant_rate
  ) %>%
  arrange(geography, time)

if (nrow(data_school) == 0) {
  stop("Delaware School Survey PDF parser extracted 0 rows from ", ex_pdf_dest)
}

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(data_school),
  hash = unname(tools::md5sum(ex_pdf_dest))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Delaware DPH Kindergarten School Survey ingestion complete!\n")
