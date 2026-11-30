# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ok -> schoolvax/schoolvax_ok)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual OSDH Kindergarten Immunization Survey reported by Oklahoma public and private schools by county, distinct from population-level OSIIS registry surveillance.
# =============================================================================
# Oklahoma OSDH Annual Kindergarten Immunization Survey Ingestion
# Source: Oklahoma State Department of Health (OSDH) Kindergarten County Survey Workbooks (.xlsx)
#   https://oklahoma.gov/health/services/personal-health/immunizations/immunization-data.html
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(readxl)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Oklahoma FIPS lookup (State = "40", 77 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ok_fips <- all_fips %>%
  filter(state == "OK", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

clean_ok_county_str <- function(x) {
  c_up <- toupper(str_squish(as.character(x)))
  c_up <- str_remove(c_up, ",\\s*(OKLAHOMA|OK).*$")
  c_up <- str_remove(c_up, "\\s+COUNTY.*$")
  c_up <- str_remove_all(c_up, "[^A-Z0-9 ]")
  c_up <- str_squish(c_up)
  ifelse(c_up == "LEFLORE", "LE FLORE", c_up)
}

cat("Downloading Oklahoma OSDH Kindergarten County Survey workbooks...\n")
kg_sources <- list(
  "2025-09-01" = "https://oklahoma.gov/content/dam/ok/en/health/health2/aem-documents/prevention-and-preparedness/immunizations/kindergarten-survey/2026/KGSCountyRates_202526_Protected.xlsx",
  "2024-09-01" = "https://oklahoma.gov/content/dam/ok/en/health/health2/aem-documents/prevention-and-preparedness/immunizations/kindergarten-survey/2025/KGSCountyRates202425locked.xlsx"
)

kg_list <- list()
for (dt_iso in names(kg_sources)) {
  dest_f <- sprintf("raw/ok_kg_%s.xlsx", substr(dt_iso, 1, 4))
  r_kg <- tryCatch(httr::GET(kg_sources[[dt_iso]], httr_cfg, httr::user_agent(ua_str),
                             httr::write_disk(dest_f, overwrite = TRUE), httr::timeout(60)),
                   error = function(e) NULL)
  if ((is.null(r_kg) || httr::status_code(r_kg) != 200) && !file.exists(dest_f)) next
  raw_sh <- suppressMessages(readxl::read_excel(dest_f, col_names = FALSE, col_types = "text"))
  hdr_idx <- which(toupper(str_squish(as.character(raw_sh[[1]]))) == "COUNTY")[1]
  if (is.na(hdr_idx) || hdr_idx >= nrow(raw_sh)) next
  hdr_nms <- str_remove_all(str_squish(as.character(raw_sh[hdr_idx, ])), "\\*+")
  hdr_nms[is.na(hdr_nms) | !nzchar(hdr_nms)] <- paste0("col_", which(is.na(hdr_nms) | !nzchar(hdr_nms)))
  df_k <- raw_sh[(hdr_idx + 1L):nrow(raw_sh), , drop = FALSE]
  names(df_k) <- make.unique(hdr_nms)

  df_k_clean <- df_k %>%
    mutate(
      cnty_raw = str_squish(County),
      county_clean = clean_ok_county_str(cnty_raw)
    ) %>%
    left_join(ok_fips, by = "county_clean") %>%
    mutate(
      geography = ifelse(county_clean %in% c("STATEWIDE", "STATE TOTAL", "TOTAL", "STATE", "OKLAHOMA TOTAL"), "40", geography)
    ) %>%
    filter(!is.na(geography)) %>%
    transmute(
      geography,
      time = dt_iso,
      age = "Kindergarten",
      schoolvax_dtap_rate = scale_pct(DTaP),
      schoolvax_polio_rate = scale_pct(Polio),
      schoolvax_mmr_rate = scale_pct(MMR),
      schoolvax_hepb_rate = scale_pct(HepB),
      schoolvax_hepa_rate = scale_pct(HepA),
      schoolvax_varicella_rate = scale_pct(Varicella),
      schoolvax_all_req_rate = scale_pct(`All Vaccines`),
      schoolvax_total_exempt_med_rate = scale_pct(Medical),
      schoolvax_total_exempt_nonmed_rate = scale_pct(`Non-Medical`),
      schoolvax_total_exempt_rate = scale_pct(Total)
    )
  kg_list[[dt_iso]] <- df_k_clean
}

data_school <- bind_rows(kg_list) %>%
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
cat("Oklahoma OSDH Kindergarten Survey ingestion complete!\n")
