# =============================================================================
# Oregon ALERT IIS Data Ingestion
# Sources:
#   1. OHA Early Childhood (2-year-old) Immunization Rates — ALERT IIS
#      CSV Endpoint: https://visual-data.dhsoha.state.or.us/t/OHA/views/EarlyChildhoodImmunization-SummaryTable/SummaryTable.csv
#   2. OHA Adolescent (13-17 year-old) Immunization Rates — ALERT IIS
#      CSV Endpoint: https://visual-data.dhsoha.state.or.us/t/OHA/views/Adolescent_immunizations_DownloadData/D-Tables.csv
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

fetch_oha_csv <- function(url) {
  resp <- httr::GET(
    url,
    httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"),
    httr::timeout(60)
  )
  if (httr::status_code(resp) != 200) return(NULL)
  txt <- httr::content(resp, "text", encoding = "UTF-8")
  if (nchar(trimws(txt)) == 0 || grepl("^\\s*<", txt)) return(NULL)
  readr::read_csv(I(txt), col_types = readr::cols(.default = "c"), show_col_types = FALSE)
}

# =============================================================================
# PART 1: Early Childhood (2-year-old) ALERT IIS Rates (Statewide + 36 Counties)
# =============================================================================
ec_base <- "https://visual-data.dhsoha.state.or.us/t/OHA/views/EarlyChildhoodImmunization-SummaryTable/SummaryTable.csv?:showVizHome=no&:embed=y"

ec_locations <- c("Statewide", or_county_fips$county_name)
ec_rows <- lapply(ec_locations, function(loc) {
  u <- paste0(ec_base, "&County=", utils::URLencode(loc, reserved = TRUE))
  df <- fetch_oha_csv(u)
  if (!is.null(df) && nrow(df) > 0) {
    df$queried_loc <- loc
    df
  } else {
    NULL
  }
})
ec_raw <- bind_rows(ec_rows)

if (nrow(ec_raw) > 0) {
  vroom::vroom_write(ec_raw, "raw/ec_alert_iis.csv.gz", delim = ",")
  ec_raw_state <- list(hash = unname(tools::md5sum("raw/ec_alert_iis.csv.gz")))

  if (!identical(process$ec_state, ec_raw_state) || !file.exists("standard/data_ec.csv.gz")) {
    ec_vax_map <- c(
      "4:3:1:3:3:1:4"     = "iis_ec_series_rate",
      "4 doses DTaP"      = "iis_ec_dtap_rate",
      "3 doses Polio"     = "iis_ec_ipv_rate",
      "1 dose MMR"        = "iis_ec_mmr_rate",
      "3 doses HIB"       = "iis_ec_hib_rate",
      "3 doses HepB"      = "iis_ec_hepb_rate",
      "1 dose Varicella"  = "iis_ec_var_rate",
      "4 doses PCV"       = "iis_ec_pcv_rate"
    )

    ec_standard <- ec_raw %>%
      mutate(
        col_name = ec_vax_map[`Measure Names`],
        val_num  = suppressWarnings(as.numeric(gsub("[%,]", "", `Measure Values`))),
        rate     = ifelse(!is.na(val_num) & val_num <= 1.0001, round(val_num * 100, 2), round(val_num, 2)),
        time     = paste0(trimws(Year), "-12-31")
      ) %>%
      filter(!is.na(col_name), !is.na(rate), grepl("^[0-9]{4}-12-31$", time)) %>%
      left_join(or_county_fips, by = c("queried_loc" = "county_name")) %>%
      mutate(geography = ifelse(queried_loc == "Statewide", "41", geography)) %>%
      filter(!is.na(geography)) %>%
      select(geography, time, col_name, rate) %>%
      group_by(geography, time, col_name) %>%
      summarize(rate = mean(rate, na.rm = TRUE), .groups = "drop") %>%
      pivot_wider(names_from = col_name, values_from = rate) %>%
      arrange(geography, time)

    vroom::vroom_write(ec_standard, "standard/data_ec.csv.gz", delim = ",")
    process$ec_state <- ec_raw_state
    dcf::dcf_process_record(updated = process)
  }
}

# =============================================================================
# PART 2: Adolescent (13-17 year-old) ALERT IIS Rates (Statewide + 36 Counties)
# =============================================================================
adol_base <- "https://visual-data.dhsoha.state.or.us/t/OHA/views/Adolescent_immunizations_DownloadData/D-Tables.csv?:showVizHome=no&:embed=y"

adol_rows <- list()
df_state_adol <- fetch_oha_csv(adol_base)
if (!is.null(df_state_adol) && nrow(df_state_adol) > 0) {
  df_state_adol$queried_loc <- "Statewide"
  adol_rows[[1]] <- df_state_adol
}
for (cnty in or_county_fips$county_name) {
  u <- paste0(adol_base, "&County%20(group)=", utils::URLencode(cnty, reserved = TRUE))
  dfc <- fetch_oha_csv(u)
  if (!is.null(dfc) && nrow(dfc) > 0) {
    dfc$queried_loc <- cnty
    adol_rows[[length(adol_rows) + 1]] <- dfc
  }
}
adol_raw <- bind_rows(adol_rows)

if (nrow(adol_raw) > 0) {
  vroom::vroom_write(adol_raw, "raw/adol_alert_iis.csv.gz", delim = ",")
  adol_raw_state <- list(hash = unname(tools::md5sum("raw/adol_alert_iis.csv.gz")))

  if (!identical(process$adol_state, adol_raw_state) || !file.exists("standard/data_adolescent.csv.gz")) {
    adol_vax_map <- c(
      "Teen series (age 13 only)" = "iis_teen_series_rate",
      "Tdap"                      = "iis_teen_tdap_rate",
      "MenACWY"                   = "iis_teen_mcv4_rate",
      "HPV complete"              = "iis_teen_hpv_rate",
      "HPV initiation"            = "iis_teen_hpv_initiated_rate",
      "Flu"                       = "iis_teen_flu_rate",
      "COVID (any)"               = "iis_teen_covid_rate"
    )

    year_col <- intersect(c("Year of Reportyear", "Year"), names(adol_raw))[1]

    adol_standard <- adol_raw %>%
      mutate(
        col_name = adol_vax_map[`Measure Names`],
        val_num  = suppressWarnings(as.numeric(gsub("[%,]", "", `Measure Values`))),
        rate     = ifelse(!is.na(val_num) & val_num <= 1.0001, round(val_num * 100, 2), round(val_num, 2)),
        yr_str   = trimws(.data[[year_col]]),
        time     = paste0(yr_str, "-12-31")
      ) %>%
      filter(!is.na(col_name), !is.na(rate), grepl("^[0-9]{4}-12-31$", time)) %>%
      left_join(or_county_fips, by = c("queried_loc" = "county_name")) %>%
      mutate(geography = ifelse(queried_loc == "Statewide", "41", geography)) %>%
      filter(!is.na(geography)) %>%
      select(geography, time, col_name, rate) %>%
      group_by(geography, time, col_name) %>%
      summarize(rate = mean(rate, na.rm = TRUE), .groups = "drop") %>%
      pivot_wider(names_from = col_name, values_from = rate) %>%
      arrange(geography, time)

    vroom::vroom_write(adol_standard, "standard/data_adolescent.csv.gz", delim = ",")
    process$adol_state <- adol_raw_state
    dcf::dcf_process_record(updated = process)
  }
}
