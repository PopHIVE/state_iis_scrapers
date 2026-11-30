# =============================================================================
# South Carolina SIMON Immunization Information System Ingestion
# Source: SC DPH SIMON Flu Vaccination Coverage Estimates PDF
#   https://dph.sc.gov/sites/scdph/files/2026-11/Flu_Vaccination_Coverage_Estimates_20261027.pdf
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

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Downloading South Carolina SIMON Flu Vaccination Coverage PDF...\n")
flu_pdf_url <- "https://dph.sc.gov/sites/scdph/files/2026-11/Flu_Vaccination_Coverage_Estimates_20261027.pdf"
flu_pdf_dest <- "raw/sc_simon_flu_coverage.pdf"
r_flu <- httr::GET(flu_pdf_url, httr_cfg, httr::user_agent(ua_str),
                   httr::write_disk(flu_pdf_dest, overwrite = TRUE), httr::timeout(60))
httr::stop_for_status(r_flu)

flu_txt <- paste(pdftools::pdf_text(flu_pdf_dest), collapse = "\n")
dt_m <- str_match(flu_txt, "-\\s*([0-9]{2}/[0-9]{2}/20[0-9]{2})\\)")
flu_date <- if (!is.na(dt_m[1, 2])) as.character(as.Date(dt_m[1, 2], format = "%m/%d/%Y")) else format(Sys.Date(), "%Y-%m-01")

flu_ages <- list(
  "6 Months - 18 Years" = "6\\s*mo\\s*-\\s*18\\s*yrs",
  "19-64 Years"         = "19\\s*-\\s*64\\s*yrs",
  "65+ Years"           = "65\\+\\s*yrs",
  "All"                 = "Total"
)
flu_rows <- list()
for (a_lbl in names(flu_ages)) {
  pat <- paste0(flu_ages[[a_lbl]], "\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9.]+)%")
  m <- str_match(flu_txt, pat)
  if (!is.na(m[1, 1])) {
    flu_rows[[a_lbl]] <- tibble(
      geography = "45",
      time = flu_date,
      age = a_lbl,
      iis_flu_count = as.numeric(gsub(",", "", m[1, 2])),
      iis_flu_pop   = as.numeric(gsub(",", "", m[1, 3])),
      iis_flu_rate  = as.numeric(m[1, 4])
    )
  }
}
data_resp <- bind_rows(flu_rows) %>% arrange(geography, time, age)
vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(data_resp)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("South Carolina SIMON Flu ingestion complete!\n")
