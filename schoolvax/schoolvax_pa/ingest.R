# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_pa -> schoolvax/schoolvax_pa)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Pennsylvania Department of Health (PA DOH) School Immunization Law Report (SILR) / Survey Summary by County (Kindergarten, Grade 7, Grade 12), distinct from population-level PA-SIIS registry data.
# =============================================================================
# Pennsylvania PA DOH Annual School Immunization Survey Ingestion
# Source: PA DOH Annual School Immunization Survey Summary by County (.xls / .xlsx)
#   https://www.pa.gov/agencies/health/programs/immunizations/rates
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

# Load Pennsylvania FIPS lookup (State = "42", 67 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
pa_fips <- all_fips %>%
  filter(state == "PA", nchar(geography) == 5) %>%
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

cat("Downloading Pennsylvania School Immunization Survey County workbooks...\n")
county_wb_urls <- list(
  "2025-09-01" = "https://www.pa.gov/content/dam/copapwp-pagov/en/health/documents/topics/documents/programs/immunizations/School%20Immunization%20Survey%20Summary%20by%20County%202025-2026.xls",
  "2024-09-01" = "https://www.pa.gov/content/dam/copapwp-pagov/en/health/documents/topics/documents/programs/immunizations/School%20Immunization%20Survey%20Summary%20by%20County%202024-2025.xls",
  "2023-09-01" = "https://www.pa.gov/content/dam/copapwp-pagov/en/health/documents/topics/documents/programs/immunizations/School%20Immunization%20Survey%20Summary%20by%20County%202023-2024.xlsx",
  "2022-09-01" = "https://www.pa.gov/content/dam/copapwp-pagov/en/health/documents/topics/documents/programs/immunizations/SurveySummarybyCounty_2022-2023.xlsx"
)

parse_pa_county_wb <- function(wb_path, dt_iso) {
  shs <- readxl::excel_sheets(wb_path)
  co_shs <- shs[!grepl("Document map", shs, ignore.case = TRUE)]
  rows_out <- list()

  for (sn in co_shs) {
    sh <- tryCatch(suppressMessages(readxl::read_excel(wb_path, sheet = sn, col_names = FALSE, col_types = "text")),
                   error = function(e) NULL)
    if (is.null(sh) || nrow(sh) < 8) next

    col1 <- str_squish(as.character(sh[[1]]))
    cnty_ln <- col1[grepl("^County:", col1, ignore.case = TRUE)][1]
    if (is.na(cnty_ln)) next
    cnty_nm <- str_remove(cnty_ln, "(?i)^County:\\s*[0-9]+\\s*-\\s*")
    cnty_clean <- str_remove_all(toupper(str_squish(cnty_nm)), "[^A-Z0-9 ]")
    cnty_clean <- ifelse(cnty_clean == "MC KEAN", "MCKEAN", cnty_clean)
    geo <- pa_fips$geography[match(cnty_clean, pa_fips$county_clean)]
    if (is.na(geo)) next

    hdr_r <- which(col1 == "Grade")[1]
    if (is.na(hdr_r)) next
    hdr_vec <- gsub("\\s+", " ", toupper(as.character(sh[hdr_r, ])))

    find_c <- function(pat) which(grepl(pat, hdr_vec))[1]
    c_enr  <- find_c("TOTAL STUDENTS")
    c_dtap <- find_c("^DTAP")
    c_pol  <- find_c("^POLIO")
    c_mmr  <- find_c("^MMR")
    c_hepb <- find_c("^HEPB")
    c_var2 <- find_c("VARICELLA 2")
    c_tdap <- find_c("TDAP")
    c_mcv1 <- which(grepl("^MCV 1 DOSE", hdr_vec))[1]
    c_mcv2 <- find_c("MCV 2 DOSES")
    c_med  <- find_c("MEDICAL EXEMPT")
    c_rel  <- find_c("RELIGIOUS EXEMPT")
    c_phil <- find_c("PHILOSO")

    grade_targets <- list(
      "Kindergarten" = "^Kindergarten\\s*-\\s*Total",
      "Grade 7"      = "^7th Grade\\s*-\\s*Total",
      "Grade 12"     = "^12th Grade\\s*-\\s*Total"
    )
    for (g_lbl in names(grade_targets)) {
      gr_i <- which(grepl(grade_targets[[g_lbl]], col1, ignore.case = TRUE))[1]
      if (is.na(gr_i)) next
      gv <- function(ci) if (is.na(ci)) NA_real_ else suppressWarnings(as.numeric(gsub(",", "", as.character(sh[[ci]][gr_i]))))
      enr <- gv(c_enr)
      if (is.na(enr) || enr <= 0) next
      mcv_cnt <- if (g_lbl == "Grade 7") gv(c_mcv1) else if (g_lbl == "Grade 12") gv(c_mcv2) else NA_real_

      rows_out[[length(rows_out) + 1L]] <- tibble(
        geography = geo,
        time = dt_iso,
        age = g_lbl,
        enrollment = enr,
        schoolvax_dtap_count = gv(c_dtap),
        schoolvax_polio_count = gv(c_pol),
        schoolvax_mmr_count = gv(c_mmr),
        schoolvax_hepb_count = gv(c_hepb),
        schoolvax_varicella_count = gv(c_var2),
        schoolvax_tdap_count = if (g_lbl %in% c("Grade 7", "Grade 12")) gv(c_tdap) else NA_real_,
        schoolvax_meningococcal_count = mcv_cnt,
        schoolvax_total_exempt_med_count = gv(c_med),
        schoolvax_total_exempt_rel_count = gv(c_rel),
        schoolvax_total_exempt_phil_count = gv(c_phil)
      )
    }
  }
  bind_rows(rows_out)
}

pa_sch_list <- list()
for (dt_iso in names(county_wb_urls)) {
  u <- county_wb_urls[[dt_iso]]
  ext <- ifelse(grepl("\\.xlsx$", u, ignore.case = TRUE), "xlsx", "xls")
  dest_f <- sprintf("raw/pa_school_county_%s.%s", substr(dt_iso, 1, 4), ext)
  r_w <- tryCatch(httr::GET(u, httr_cfg, httr::user_agent(ua_str),
                            httr::write_disk(dest_f, overwrite = TRUE), httr::timeout(90)),
                  error = function(e) NULL)
  if ((!is.null(r_w) && httr::status_code(r_w) == 200 && file.info(dest_f)$size > 5000) ||
      (file.exists(dest_f) && file.info(dest_f)$size > 5000)) {
    parsed <- parse_pa_county_wb(dest_f, dt_iso)
    if (nrow(parsed) > 0) pa_sch_list[[dt_iso]] <- parsed
  } else if (file.exists(dest_f)) {
    unlink(dest_f)
  }
}

sch_co_counts <- bind_rows(pa_sch_list)
sch_st_counts <- sch_co_counts %>%
  mutate(geography = "42") %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = sum(enrollment, na.rm = TRUE),
    across(ends_with("_count"), ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)),
    .groups = "drop"
  )

data_school <- bind_rows(sch_co_counts, sch_st_counts) %>%
  mutate(
    schoolvax_dtap_rate          = ifelse(!is.na(schoolvax_dtap_count) & enrollment > 0, round(schoolvax_dtap_count / enrollment * 100, 2), NA_real_),
    schoolvax_polio_rate         = ifelse(!is.na(schoolvax_polio_count) & enrollment > 0, round(schoolvax_polio_count / enrollment * 100, 2), NA_real_),
    schoolvax_mmr_rate           = ifelse(!is.na(schoolvax_mmr_count) & enrollment > 0, round(schoolvax_mmr_count / enrollment * 100, 2), NA_real_),
    schoolvax_hepb_rate          = ifelse(!is.na(schoolvax_hepb_count) & enrollment > 0, round(schoolvax_hepb_count / enrollment * 100, 2), NA_real_),
    schoolvax_varicella_rate     = ifelse(!is.na(schoolvax_varicella_count) & enrollment > 0, round(schoolvax_varicella_count / enrollment * 100, 2), NA_real_),
    schoolvax_tdap_rate          = ifelse(!is.na(schoolvax_tdap_count) & enrollment > 0, round(schoolvax_tdap_count / enrollment * 100, 2), NA_real_),
    schoolvax_meningococcal_rate = ifelse(!is.na(schoolvax_meningococcal_count) & enrollment > 0, round(schoolvax_meningococcal_count / enrollment * 100, 2), NA_real_),
    schoolvax_total_exempt_med_rate  = ifelse(!is.na(schoolvax_total_exempt_med_count) & enrollment > 0, round(schoolvax_total_exempt_med_count / enrollment * 100, 2), NA_real_),
    schoolvax_total_exempt_rel_rate  = ifelse(!is.na(schoolvax_total_exempt_rel_count) & enrollment > 0, round(schoolvax_total_exempt_rel_count / enrollment * 100, 2), NA_real_),
    schoolvax_total_exempt_phil_rate = ifelse(!is.na(schoolvax_total_exempt_phil_count) & enrollment > 0, round(schoolvax_total_exempt_phil_count / enrollment * 100, 2), NA_real_),
    schoolvax_total_exempt_rate      = ifelse(enrollment > 0, round((coalesce(schoolvax_total_exempt_med_count, 0) + coalesce(schoolvax_total_exempt_rel_count, 0) + coalesce(schoolvax_total_exempt_phil_count, 0)) / enrollment * 100, 2), NA_real_)
  ) %>%
  arrange(geography, time, age)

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
cat("Pennsylvania PA DOH School Survey ingestion complete!\n")
