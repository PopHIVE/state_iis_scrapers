# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_md -> schoolvax/schoolvax_md)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Maryland Department of Health (MDH) Center for Immunization Kindergarten Vaccine Coverage Survey of enrolled public and private kindergarten students across Maryland's 24 jurisdictions, distinct from population-level ImmuNet IIS registry data.
# =============================================================================
# Maryland MDH Annual Kindergarten Vaccine Coverage Survey Ingestion
# Source: MDH Center for Immunization Annual Kindergarten Coverage Reports (.pdf / .xlsx)
#   https://health.maryland.gov/phpa/OIDEOR/IMMUN/Shared%20Documents/rate_tables/2025-26%20Kindergarten%20Vaccine%20Coverage%20Rates_Final.pdf
#   https://health.maryland.gov/phpa/OIDEOR/IMMUN/Shared%20Documents/rate_tables/Percent%20of%20Kindergarteners%20Vaccinated%20by%20School%202025-2026.xlsx
# =============================================================================

library(dplyr)
library(httr)
library(readxl)
library(pdftools)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Maryland FIPS lookup (State = "24", 23 counties + Baltimore city = 24)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
md_fips <- all_fips %>%
  filter(state == "MD", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_replace("\\s+CITY$", " CITY") %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

map_md_geo <- function(x) {
  c_up <- str_remove_all(toupper(str_squish(as.character(x))), "[^A-Z0-9 ]")
  case_when(
    c_up %in% c("STATE OF MARYLAND", "MARYLAND", "STATEWIDE", "TOTAL") ~ "STATE_MD",
    c_up %in% c("BALTIMORE CITY", "CITY OF BALTIMORE") ~ "BALTIMORE CITY",
    c_up %in% c("BALTIMORE COUNTY", "BALTIMORE") ~ "BALTIMORE",
    c_up %in% c("ST MARYS", "ST MARYS COUNTY", "SAINT MARYS", "SAINT MARYS COUNTY") ~ "ST MARYS",
    c_up %in% c("PRINCE GEORGES", "PRINCE GEORGES COUNTY") ~ "PRINCE GEORGES",
    c_up %in% c("QUEEN ANNES", "QUEEN ANNES COUNTY") ~ "QUEEN ANNES",
    TRUE ~ str_remove(c_up, "\\s+COUNTY$")
  )
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Downloading Maryland MDH Kindergarten County Coverage PDFs...\n")
pdf_candidates <- list(
  "2025-09-01" = "https://health.maryland.gov/phpa/OIDEOR/IMMUN/Shared%20Documents/rate_tables/2025-26%20Kindergarten%20Vaccine%20Coverage%20Rates_Final.pdf",
  "2024-09-01" = "https://health.maryland.gov/phpa/OIDEOR/IMMUN/Shared%20Documents/rate_tables/2024-25%20Kindergarten%20Vaccine%20Coverage%20Rates_Final.pdf",
  "2023-09-01" = "https://health.maryland.gov/phpa/OIDEOR/IMMUN/Shared%20Documents/rate_tables/2023-24%20Kindergarten%20Vaccine%20Coverage%20Rates_Final.pdf",
  "2022-09-01" = "https://health.maryland.gov/phpa/OIDEOR/IMMUN/Shared%20Documents/rate_tables/2022-23%20Kindergarten%20Vaccine%20Coverage%20Rates_Final.pdf"
)

parse_md_kg_pdf <- function(pdf_path, time_iso) {
  txt <- paste(pdftools::pdf_text(pdf_path), collapse = "\n")
  lines <- str_squish(unlist(str_split(txt, "\n")))
  lines <- lines[nzchar(lines)]
  rows_out <- list()
  pat <- "^([A-Za-z .']+?)\\s+([0-9,]+)\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)$"
  for (ln in lines) {
    m <- str_match(ln, pat)
    if (!is.na(m[1, 1])) {
      jur <- map_md_geo(m[1, 2])
      geo <- if (jur == "STATE_MD") "24" else md_fips$geography[match(jur, md_fips$county_clean)]
      if (!is.na(geo)) {
        med_r <- as.numeric(m[1, 9])
        rel_r <- as.numeric(m[1, 10])
        rows_out[[length(rows_out) + 1L]] <- tibble(
          geography = geo,
          time = time_iso,
          age = "Kindergarten",
          enrollment = as.numeric(gsub(",", "", m[1, 3])),
          schoolvax_dtap_rate             = as.numeric(m[1, 4]),
          schoolvax_polio_rate            = as.numeric(m[1, 5]),
          schoolvax_mmr_rate              = as.numeric(m[1, 6]),
          schoolvax_hepb_rate             = as.numeric(m[1, 7]),
          schoolvax_varicella_rate        = as.numeric(m[1, 8]),
          schoolvax_total_exempt_med_rate = med_r,
          schoolvax_total_exempt_rel_rate = rel_r,
          schoolvax_total_exempt_rate     = round(med_r + rel_r, 2)
        )
      }
    }
  }
  bind_rows(rows_out)
}

kg_dfs <- list()
for (dt_iso in names(pdf_candidates)) {
  dest_p <- sprintf("raw/md_kg_%s.pdf", substr(dt_iso, 1, 4))
  rp <- tryCatch(httr::GET(pdf_candidates[[dt_iso]], httr_cfg, httr::user_agent(ua_str),
                           httr::write_disk(dest_p, overwrite = TRUE), httr::timeout(45)),
                 error = function(e) NULL)
  if (!is.null(rp) && httr::status_code(rp) == 200 && file.info(dest_p)$size > 1000) {
    parsed <- tryCatch(parse_md_kg_pdf(dest_p, dt_iso), error = function(e) tibble())
    if (nrow(parsed) > 0) kg_dfs[[dt_iso]] <- parsed
  } else if (file.exists(dest_p)) {
    unlink(dest_p)
  }
}

# Fallback/supplement from School-level Excel if needed
if (length(kg_dfs) == 0) {
  xlsx_u <- "https://health.maryland.gov/phpa/OIDEOR/IMMUN/Shared%20Documents/rate_tables/Percent%20of%20Kindergarteners%20Vaccinated%20by%20School%202025-2026.xlsx"
  xlsx_d <- "raw/md_kg_schools_2025.xlsx"
  rx <- httr::GET(xlsx_u, httr_cfg, httr::user_agent(ua_str), httr::write_disk(xlsx_d, overwrite = TRUE), httr::timeout(60))
  httr::stop_for_status(rx)
  sh_k <- suppressMessages(readxl::read_excel(xlsx_d, sheet = "Kindergarten", col_names = FALSE, col_types = "text"))
  hdr_i <- which(toupper(str_squish(as.character(sh_k[[1]]))) == "SCHOOL NAME")[1]
  df_k <- sh_k[(hdr_i + 1L):nrow(sh_k), 1:11]
  names(df_k) <- c("School", "County", "Type", "Enrolled", "MedEx", "RelEx", "DTaP", "Polio", "MMR", "HepB", "Var")
  df_k_num <- df_k %>%
    mutate(
      jur = map_md_geo(County),
      enr = suppressWarnings(as.numeric(Enrolled)),
      across(c(MedEx, RelEx, DTaP, Polio, MMR, HepB, Var), ~ suppressWarnings(as.numeric(.x)))
    ) %>%
    left_join(md_fips, by = c("jur" = "county_clean")) %>%
    filter(!is.na(geography), !is.na(enr), enr > 0)
  co_agg <- df_k_num %>%
    group_by(geography) %>%
    summarise(
      enrollment = sum(enr, na.rm = TRUE),
      schoolvax_dtap_rate             = round(weighted.mean(DTaP, enr, na.rm = TRUE), 1),
      schoolvax_polio_rate            = round(weighted.mean(Polio, enr, na.rm = TRUE), 1),
      schoolvax_mmr_rate              = round(weighted.mean(MMR, enr, na.rm = TRUE), 1),
      schoolvax_hepb_rate             = round(weighted.mean(HepB, enr, na.rm = TRUE), 1),
      schoolvax_varicella_rate        = round(weighted.mean(Var, enr, na.rm = TRUE), 1),
      schoolvax_total_exempt_med_rate = round(weighted.mean(MedEx, enr, na.rm = TRUE), 1),
      schoolvax_total_exempt_rel_rate = round(weighted.mean(RelEx, enr, na.rm = TRUE), 1),
      .groups = "drop"
    ) %>%
    mutate(time = "2025-09-01", age = "Kindergarten",
           schoolvax_total_exempt_rate = round(schoolvax_total_exempt_med_rate + schoolvax_total_exempt_rel_rate, 1))
  kg_dfs[["2025-09-01"]] <- co_agg
}

data_school <- bind_rows(kg_dfs) %>%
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
cat("Maryland MDH Kindergarten Survey ingestion complete!\n")
