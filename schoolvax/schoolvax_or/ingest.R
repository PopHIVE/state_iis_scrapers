# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_or -> schoolvax/schoolvax_or)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Oregon Health Authority (OHA) School and Child Care Immunization Reports (K-12 and Preschool/Child Care), distinct from population-level ALERT IIS registry data.
# =============================================================================
# Oregon OHA Annual School & Preschool/Child Care Immunization Survey Ingestion
# Sources:
#   1. K-12:      https://www.oregon.gov/oha/PH/PREVENTIONWELLNESS/VACCINESIMMUNIZATION/GETTINGIMMUNIZED/Documents/SchK-12.xlsx
#   2. Preschool: https://www.oregon.gov/oha/PH/PREVENTIONWELLNESS/VACCINESIMMUNIZATION/GETTINGIMMUNIZED/Documents/SchPreschool.xlsx
# =============================================================================

library(dplyr)
library(tidyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

all_fips <- vroom::vroom("../../resources/all_fips.csv.gz",
                         show_col_types = FALSE,
                         col_types = list(geography = "c"))

or_county_fips <- all_fips %>%
  filter(nchar(geography) == 5, substr(geography, 1, 2) == "41") %>%
  select(geography, geography_name) %>%
  mutate(county_name = sub(" County$", "", geography_name))

base_url <- paste0(
  "https://www.oregon.gov/oha/PH/PREVENTIONWELLNESS/VACCINESIMMUNIZATION/",
  "GETTINGIMMUNIZED/Documents/"
)
k12_url       <- paste0(base_url, "SchK-12.xlsx")
preschool_url <- paste0(base_url, "SchPreschool.xlsx")

download.file(k12_url,       "raw/SchK-12.xlsx",       mode = "wb", quiet = TRUE)
download.file(preschool_url, "raw/SchPreschool.xlsx",  mode = "wb", quiet = TRUE)

raw_state <- list(
  k12_hash       = unname(tools::md5sum("raw/SchK-12.xlsx")),
  preschool_hash = unname(tools::md5sum("raw/SchPreschool.xlsx"))
)

if (!identical(process$raw_state, raw_state) ||
    !file.exists("standard/data_k12.csv.gz") ||
    !file.exists("standard/data_preschool.csv.gz")) {

  read_oha_school <- function(path) {
    sheet_name <- readxl::excel_sheets(path)[1]
    year_match <- regmatches(sheet_name, regexpr("[0-9]{4}", sheet_name))
    school_year_end <- if (length(year_match) == 1) {
      paste0(year_match, "-06-30")
    } else {
      paste0(format(Sys.Date(), "%Y"), "-06-30")
    }

    df <- readxl::read_excel(path, sheet = sheet_name, col_names = TRUE,
                             col_types = "text", .name_repair = "minimal") %>%
      filter(!is.na(Agency), nchar(trimws(Agency)) > 0)

    count_cols <- grep("^#", names(df), value = TRUE)
    df <- df %>%
      mutate(across(all_of(count_cols), ~ suppressWarnings(as.numeric(gsub(",", "", .x)))))

    list(data = df, time = school_year_end)
  }

  enroll_col <- "# Documentation Required (Adjusted Enrollment)"

  # K-12
  k12_obj  <- read_oha_school("raw/SchK-12.xlsx")
  k12_df   <- k12_obj$data
  k12_time <- k12_obj$time

  k12_pairs <- list(
    "# Vaccinated: DTaP/Tdap"      = "schoolvax_child_dtap_rate",
    "# Vaccinated: Polio"          = "schoolvax_child_ipv_rate",
    "# Vaccinated: Varicella"      = "schoolvax_child_var_rate",
    "# Vaccinated: MMR2"           = "schoolvax_child_mmr_rate",
    "# Vaccinated: HepB"           = "schoolvax_child_hepb_rate",
    "# Vaccinated: HepA"           = "schoolvax_child_hepa_rate",
    "# With All Vaccines Required" = "schoolvax_child_series_rate"
  )
  k12_pairs <- k12_pairs[names(k12_pairs) %in% names(k12_df)]

  k12_data <- k12_df %>%
    mutate(enrollment = as.numeric(.[[enroll_col]])) %>%
    filter(!is.na(enrollment), enrollment > 0) %>%
    group_by(county_name = Agency) %>%
    summarize(
      enrollment = sum(enrollment, na.rm = TRUE),
      across(all_of(names(k12_pairs)), ~ sum(as.numeric(.x), na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    left_join(or_county_fips, by = "county_name") %>%
    filter(!is.na(geography)) %>%
    mutate(time = k12_time)

  for (cnt_col in names(k12_pairs)) {
    k12_data[[k12_pairs[[cnt_col]]]] <- round(k12_data[[cnt_col]] / k12_data$enrollment * 100, 1)
  }

  k12_state <- k12_data %>%
    summarize(
      enrollment = sum(enrollment),
      across(all_of(names(k12_pairs)), sum),
      geography = "41",
      time = k12_time
    )
  for (cnt_col in names(k12_pairs)) {
    k12_state[[k12_pairs[[cnt_col]]]] <- round(k12_state[[cnt_col]] / k12_state$enrollment * 100, 1)
  }

  output_cols_k12 <- c("geography", "time", unname(unlist(k12_pairs)))
  k12_standard <- bind_rows(k12_data[output_cols_k12], k12_state[output_cols_k12])

  # Preschool
  ps_obj  <- read_oha_school("raw/SchPreschool.xlsx")
  ps_df   <- ps_obj$data
  ps_time <- ps_obj$time

  ps_pairs <- list(
    "# Vaccinated: DTaP/Tdap"      = "schoolvax_infant_dtap_rate",
    "# Vaccinated: Polio"          = "schoolvax_infant_ipv_rate",
    "# Vaccinated: Varicella"      = "schoolvax_infant_var_rate",
    "# Vaccinated: MMR1"           = "schoolvax_infant_mmr_rate",
    "# Vaccinated: HepB"           = "schoolvax_infant_hepb_rate",
    "# Vaccinated: HepA"           = "schoolvax_infant_hepa_rate",
    "# Vaccinated: Hib"            = "schoolvax_infant_hib_rate",
    "# With All Vaccines Required" = "schoolvax_infant_series_rate"
  )
  ps_pairs <- ps_pairs[names(ps_pairs) %in% names(ps_df)]

  ps_data <- ps_df %>%
    mutate(enrollment = as.numeric(.[[enroll_col]])) %>%
    filter(!is.na(enrollment), enrollment > 0) %>%
    group_by(county_name = Agency) %>%
    summarize(
      enrollment = sum(enrollment, na.rm = TRUE),
      across(all_of(names(ps_pairs)), ~ sum(as.numeric(.x), na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    left_join(or_county_fips, by = "county_name") %>%
    filter(!is.na(geography)) %>%
    mutate(time = ps_time)

  for (cnt_col in names(ps_pairs)) {
    ps_data[[ps_pairs[[cnt_col]]]] <- round(ps_data[[cnt_col]] / ps_data$enrollment * 100, 1)
  }

  ps_state <- ps_data %>%
    summarize(
      enrollment = sum(enrollment),
      across(all_of(names(ps_pairs)), sum),
      geography = "41",
      time = ps_time
    )
  for (cnt_col in names(ps_pairs)) {
    ps_state[[ps_pairs[[cnt_col]]]] <- round(ps_state[[cnt_col]] / ps_state$enrollment * 100, 1)
  }

  output_cols_ps <- c("geography", "time", unname(unlist(ps_pairs)))
  ps_standard <- bind_rows(ps_data[output_cols_ps], ps_state[output_cols_ps])

  vroom::vroom_write(k12_standard, "standard/data_k12.csv.gz",      delim = ",")
  vroom::vroom_write(ps_standard,  "standard/data_preschool.csv.gz", delim = ",")

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
