# =============================================================================
# Iowa IIS Data Ingestion
# Source: Iowa HHS — IRIS (Immunization Registry Information System)
# Dashboards:
#   - 2-Year-Olds: https://data.idph.state.ia.us/t/IDPH-DataViz/views/Immunization2yearold/Map
#   - Adolescents: https://data.idph.state.ia.us/t/IDPH-DataViz/views/ImmunizationADL/Map
#   - Adults:      https://data.idph.state.ia.us/t/IDPH-DataViz/views/ImmunizationAdult/Map
# Notes:
#   - Server uses a self-signed/state CA SSL certificate (ssl_verifypeer = FALSE).
#   - Appending `?:showVizHome=no&:embed=y` + `&Immunization=...&Year=...` to
#     `Map.csv` and `StateTimeTrend.csv` exports underlying county and state data
#     as proportions (0–1), converted here to percentages (0–100).
# =============================================================================

library(dplyr)
library(tidyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

tableau_base <- "https://data.idph.state.ia.us/t/IDPH-DataViz/views"

fetch_ia_csv <- function(view_path, params = list()) {
  q <- c(list(":showVizHome" = "no", ":embed" = "y"), params)
  qs <- paste(
    mapply(function(k, v) {
      paste0(utils::URLencode(k, reserved = FALSE), "=",
             utils::URLencode(as.character(v), reserved = TRUE))
    }, names(q), q),
    collapse = "&"
  )
  url <- paste0(tableau_base, "/", view_path, ".csv?", qs)
  resp <- httr::GET(
    url,
    httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"),
    httr::config(ssl_verifypeer = FALSE),
    httr::timeout(60)
  )
  if (httr::status_code(resp) != 200) {
    stop("Iowa Tableau CSV HTTP ", httr::status_code(resp), " for ", url)
  }
  txt <- httr::content(resp, "text", encoding = "UTF-8")
  if (nchar(trimws(txt)) == 0 || grepl("^\\s*<!DOCTYPE|^\\s*<html", txt, ignore.case = TRUE)) {
    stop("Invalid/empty CSV response for ", url)
  }
  readr::read_csv(I(txt), col_types = readr::cols(.default = "c"), show_col_types = FALSE)
}

# The 2-year-old and adolescent exports send proportions (0.8368); the adult
# exports send percent strings ("49.3%"). Values over 100% are real (registry
# doses exceed the Census denominator), so scale is set per feed, never
# inferred from the size of a value. Stop if a feed changes format.
# The format check only looks at values that parse as numbers; suppression
# markers ("*", "<5", "N/A", ...) become NA and are logged, not fatal.
parse_rate <- function(x, unit = c("proportion", "percent"), feed = "Iowa feed") {
  unit <- match.arg(unit)
  x <- trimws(x)
  val <- suppressWarnings(as.numeric(gsub("[%,]", "", x)))
  is_number <- !is.na(val)
  has_pct_sign <- grepl("%$", x)
  if (unit == "proportion" && any(has_pct_sign[is_number])) {
    stop(feed, " expected proportions but contains percent strings")
  }
  if (unit == "percent" && !all(has_pct_sign[is_number])) {
    stop(feed, " expected percent strings but contains bare numbers")
  }
  suppressed <- unique(x[!is.na(x) & x != "" & !is_number])
  if (length(suppressed) > 0) {
    message(feed, ": treating non-numeric values as suppressed (NA): ",
            paste(head(suppressed, 10), collapse = ", "))
  }
  if (unit == "proportion") val <- val * 100
  round(val, 2)
}

# Each feed must have one row per key (e.g. Year + Immunization). Checked right
# after fetching so a layout change names the feed that changed.
check_one_row_per_key <- function(df, keys, feed) {
  dups <- df %>%
    count(across(all_of(keys))) %>%
    filter(n > 1)
  if (nrow(dups) > 0) {
    examples <- paste(head(do.call(paste, c(dups[keys], sep = "/")), 10),
                      collapse = ", ")
    stop("Iowa feed ", feed, " has more than one row per ",
         paste(keys, collapse = "/"), ": ", examples)
  }
  invisible(df)
}

normalize_county <- function(x) {
  tolower(gsub("[^[:alnum:]]", "", trimws(x)))
}

# -----------------------------------------------------------------------------
# 1. Fetch statewide historical trends (discovers available years & vaccines)
# -----------------------------------------------------------------------------
state_2yr  <- fetch_ia_csv("Immunization2yearold/StateTimeTrend")
state_adl  <- fetch_ia_csv("ImmunizationADL/StateTimeTrend")
state_adlt <- fetch_ia_csv("VaccineProfile/AdultVaccines")

infant_vax_map <- c(
  "4-3-1-3-3-1-4" = "iis_infant_series_rate",
  "4 DTaP"        = "iis_infant_dtap_rate",
  "3 Polio"       = "iis_infant_ipv_rate",
  "1 MMR"         = "iis_infant_mmr_rate",
  "3 Hib"         = "iis_infant_hib_rate",
  "3 Hep B"       = "iis_infant_hepb_rate",
  "1 Varicella"   = "iis_infant_var_rate",
  "4 PCV"         = "iis_infant_pcv_rate"
)

teen_vax_map <- c(
  "3-1-2-1-2 Series" = "iis_teen_series_rate",
  "1 Td/Tdap"        = "iis_teen_tdap_rate",
  "1 Meningococcal"  = "iis_teen_mcv4_rate",
  "2 MMR"            = "iis_teen_mmr_rate",
  "2 Varicella"      = "iis_teen_var_rate",
  "3 Hepatitis B"    = "iis_teen_hepb_rate"
)

adult_vax_map <- c(
  "1 Tdap - Age 19-64 Years"        = "iis_adult_tdap_rate",
  "HPV Complete - Age 19-26 Years"  = "iis_adult_hpv_rate",
  "HepA Complete - Age 19-49 Years" = "iis_adult_hepa_rate",
  "HepB Complete - Age 19-59 Years" = "iis_adult_hepb_rate",
  "Zoster Complete - 50 Years+"     = "iis_senior_zoster_rate"
)

state_2yr  <- state_2yr  %>% filter(Immunization %in% names(infant_vax_map))
state_adl  <- state_adl  %>% filter(Immunization %in% names(teen_vax_map))
state_adlt <- state_adlt %>% filter(Immunization %in% names(adult_vax_map))
check_one_row_per_key(state_2yr,  c("Year", "Immunization"), "Immunization2yearold/StateTimeTrend")
check_one_row_per_key(state_adl,  c("Year", "Immunization"), "ImmunizationADL/StateTimeTrend")
check_one_row_per_key(state_adlt, c("Year", "Immunization"), "VaccineProfile/AdultVaccines")

# Determine recent 3 years to pull at county level (keeps periodic build fast)
years_2yr  <- sort(unique(as.integer(state_2yr$Year)), decreasing = TRUE)
years_2yr  <- head(years_2yr[!is.na(years_2yr)], 3)

years_adl  <- sort(unique(as.integer(state_adl$Year)), decreasing = TRUE)
years_adl  <- head(years_adl[!is.na(years_adl)], 3)

years_adlt <- sort(unique(as.integer(state_adlt$Year)), decreasing = TRUE)
years_adlt <- head(years_adlt[!is.na(years_adlt)], 3)

# -----------------------------------------------------------------------------
# 2. Fetch county-level rates across cohorts, vaccines, and recent years
# -----------------------------------------------------------------------------
pull_cohort_counties <- function(workbook, vax_map, yrs, unit) {
  rows <- list()
  for (yr in yrs) {
    for (vax_label in names(vax_map)) {
      df <- tryCatch(
        fetch_ia_csv(paste0(workbook, "/Map"), list(Immunization = vax_label, Year = yr)),
        error = function(e) {
          message("Skipping ", workbook, " ", vax_label, " ", yr, ": ", conditionMessage(e))
          NULL
        }
      )
      if (!is.null(df) && nrow(df) > 0 && "County" %in% names(df) && "Rate of Immunization" %in% names(df)) {
        feed <- paste0(workbook, "/Map (", vax_label, ", ", yr, ")")
        df <- df %>% mutate(County = trimws(County))
        check_one_row_per_key(df, "County", feed)
        rows[[length(rows) + 1]] <- tibble::tibble(
          county_name = df$County,
          year        = as.integer(yr),
          col_name    = unname(vax_map[[vax_label]]),
          rate        = parse_rate(df[["Rate of Immunization"]], unit, feed)
        )
      }
    }
  }
  bind_rows(rows)
}

county_infant <- pull_cohort_counties("Immunization2yearold", infant_vax_map, years_2yr,  "proportion")
county_teen   <- pull_cohort_counties("ImmunizationADL",      teen_vax_map,   years_adl,  "proportion")
county_adult  <- pull_cohort_counties("ImmunizationAdult",    adult_vax_map,  years_adlt, "percent")

raw_combined <- bind_rows(
  county_infant %>% mutate(level = "county"),
  county_teen   %>% mutate(level = "county"),
  county_adult  %>% mutate(level = "county"),
  state_2yr %>%
    transmute(county_name = "Iowa", year = as.integer(Year),
              col_name = unname(infant_vax_map[Immunization]),
              rate = parse_rate(`Rate of Immunization`, "proportion",
                                "Immunization2yearold/StateTimeTrend"),
              level = "state"),
  state_adl %>%
    transmute(county_name = "Iowa", year = as.integer(Year),
              col_name = unname(teen_vax_map[Immunization]),
              rate = parse_rate(`Rate of Immunization`, "proportion",
                                "ImmunizationADL/StateTimeTrend"),
              level = "state"),
  state_adlt %>%
    transmute(county_name = "Iowa", year = as.integer(Year),
              col_name = unname(adult_vax_map[Immunization]),
              rate = parse_rate(`Rate of Immunization`, "percent",
                                "VaccineProfile/AdultVaccines"),
              level = "state")
) %>%
  filter(!is.na(year), !is.na(col_name), !is.na(rate))

vroom::vroom_write(raw_combined, "raw/iris_immunizations.csv.gz", delim = ",")
raw_state <- list(hash = unname(tools::md5sum("raw/iris_immunizations.csv.gz")))

if (!identical(process$raw_state, raw_state) || !file.exists("standard/data.csv.gz")) {

  all_fips <- vroom::vroom("../../resources/all_fips.csv.gz",
                           show_col_types = FALSE,
                           col_types = list(geography = "c"))

  ia_county_fips <- all_fips %>%
    filter(nchar(geography) == 5, substr(geography, 1, 2) == "19") %>%
    select(geography, geography_name) %>%
    mutate(county_key = normalize_county(sub(" County$", "", geography_name)))

  data_with_geography <- raw_combined %>%
    mutate(county_key = normalize_county(county_name)) %>%
    left_join(ia_county_fips, by = "county_key") %>%
    mutate(
      geography = case_when(
        level == "state" ~ "19",
        !is.na(geography) ~ geography,
        TRUE ~ NA_character_
      ),
      time = paste0(year, "-12-31")
    )

  unmapped_counties <- unique(data_with_geography$county_name[
    data_with_geography$level == "county" & is.na(data_with_geography$geography)
  ])
  if (length(unmapped_counties) > 0) {
    stop("Iowa county names not matched to FIPS: ",
         paste(unmapped_counties, collapse = ", "))
  }

  duplicate_rows <- data_with_geography %>%
    count(geography, time, col_name) %>%
    filter(n > 1)
  if (nrow(duplicate_rows) > 0) {
    examples <- paste(
      head(paste(duplicate_rows$geography, duplicate_rows$time,
                 duplicate_rows$col_name, sep = "/"), 10),
      collapse = ", "
    )
    stop("Duplicate Iowa geography/time/measure rows: ", examples)
  }

  data_standard <- data_with_geography %>%
    filter(!is.na(geography), !is.na(time)) %>%
    select(geography, time, col_name, rate) %>%
    pivot_wider(names_from = col_name, values_from = rate) %>%
    arrange(geography, time)

  vroom::vroom_write(data_standard, "standard/data.csv.gz", delim = ",")

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
