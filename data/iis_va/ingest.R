# =============================================================================
# Virginia IIS Data Ingestion (VIIS), data.virginia.gov (CKAN portal)
# Source 1: VDH Respiratory Disease Vaccines (COVID-19, influenza)
#   -> standard/data.csv.gz, standard/data_race_ethnicity.csv.gz
# Source 2: VDH Childhood Immunization (MMR and 8 other childhood vaccines)
#   -> standard/data_childhood.csv.gz, standard/data_childhood_demographic.csv.gz
# =============================================================================

library(dplyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# -----------------------------------------------------------------------------
# 1. Download raw data (stored compressed as .csv.gz)
# -----------------------------------------------------------------------------
csv_url <- paste0(
  "https://data.virginia.gov/dataset/",
  "f90989a2-0218-4f0d-b276-2ed798f538ec/",
  "resource/95c732d9-b69b-4c60-87f7-",
  "d75c567d4223/download/",
  "vdh-covid-19-vaccine-population-metrix.csv"
)

resp <- httr::GET(
  csv_url,
  httr::user_agent(
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"
  ),
  httr::timeout(120)
)
con <- gzfile("raw/vdh-vaccine-metrix.csv.gz", "wb")
writeBin(httr::content(resp, "raw"), con)
close(con)

raw_state <- list(
  hash = tools::md5sum("raw/vdh-vaccine-metrix.csv.gz")
)

if (!identical(process$raw_state, raw_state)) {

  # -----------------------------------------------------------
  # 2. Read raw data
  # -----------------------------------------------------------
  data_raw <- vroom::vroom(
    "raw/vdh-vaccine-metrix.csv.gz",
    show_col_types = FALSE,
    col_types = list(FIPS = "c")
  )

  # -----------------------------------------------------------
  # 3. Process age-group data (primary)
  # -----------------------------------------------------------
  data_age <- data_raw %>%
    filter(INDICATOR == "Age_Group") %>%
    mutate(
      geography = sprintf(
        "%05s", as.character(FIPS)
      ),
      time = format(REPORT_DATE, "%Y-%m-%d"),
      age = SUB_INDICATOR,
      iis_covid_dose_count = as.numeric(
        COVID_VACCINE_COUNT
      ),
      iis_covid_people_count = as.numeric(
        COVID_19_PEOPLE_COUNT
      ),
      iis_flu_dose_count = as.numeric(
        FLU_VACCINE_COUNT
      ),
      iis_flu_people_count = as.numeric(
        FLU_PEOPLE_COUNT
      ),
      iis_covid_rate = as.numeric(
        COVID_VACCINE_RATE
      ),
      iis_flu_rate = as.numeric(
        FLU_VACCINE_RATE
      ),
      season = VACCINE_RESPIRATORY_SEASON
    ) %>%
    select(
      geography, time, age, season,
      iis_covid_dose_count, iis_covid_people_count,
      iis_flu_dose_count, iis_flu_people_count,
      iis_covid_rate, iis_flu_rate
    )

  # -----------------------------------------------------------
  # 4. Process race/ethnicity data
  # -----------------------------------------------------------
  data_re <- data_raw %>%
    filter(INDICATOR == "Race and Ethnicity") %>%
    mutate(
      geography = sprintf(
        "%05s", as.character(FIPS)
      ),
      time = format(REPORT_DATE, "%Y-%m-%d"),
      race_ethnicity = SUB_INDICATOR,
      iis_covid_rate = as.numeric(
        COVID_VACCINE_RATE
      ),
      iis_flu_rate = as.numeric(
        FLU_VACCINE_RATE
      ),
      season = VACCINE_RESPIRATORY_SEASON
    ) %>%
    select(
      geography, time, race_ethnicity, season,
      iis_covid_rate, iis_flu_rate
    )

  # -----------------------------------------------------------
  # 5. Write standardized output
  # -----------------------------------------------------------
  vroom::vroom_write(
    data_age,
    "standard/data.csv.gz",
    delim = ","
  )
  vroom::vroom_write(
    data_re,
    "standard/data_race_ethnicity.csv.gz",
    delim = ","
  )

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}

# =============================================================================
# Source 2: VDH Childhood Immunization (VIIS)
# https://data.virginia.gov/dataset/vdh_gcp_t_pud_childhood_immunization
# https://www.vdh.virginia.gov/immunization/datamanagement/childhood-vaccinations/
#   -> standard/data_childhood.csv.gz (133 localities + statewide)
#   -> standard/data_childhood_demographic.csv.gz (statewide race/ethnicity, sex)
# VDH publishes only the current weekly snapshot (refreshed Tuesdays), so each
# snapshot is kept in raw/ under its report date and the standard files are
# rebuilt from all snapshots to accumulate a time series.
# =============================================================================
ua <- httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)")
child_url <- paste0(
  "https://data.virginia.gov/dataset/",
  "1bf55626-7cab-4721-b313-b61f108749ef/resource/",
  "2d4d91de-3ae8-4595-bfdc-ad6f4515208a/download/",
  "t_pud_childhood_immunization.csv"
)
pkg <- tryCatch(
  jsonlite::fromJSON(httr::content(
    httr::GET(
      paste0(
        "https://data.virginia.gov/api/3/action/package_show",
        "?id=vdh_gcp_t_pud_childhood_immunization"
      ),
      ua, httr::timeout(60)
    ),
    as = "text", encoding = "UTF-8"
  )),
  error = function(e) NULL
)
if (!is.null(pkg) && isTRUE(pkg$success)) {
  res <- pkg$result$resources
  csv_res <- res$url[toupper(res$format) == "CSV"]
  if (length(csv_res)) child_url <- csv_res[1]
}

child_resp <- tryCatch(
  httr::GET(child_url, ua, httr::timeout(120)),
  error = function(e) NULL
)
if (!is.null(child_resp) && httr::status_code(child_resp) == 200) {
  child_new <- readr::read_csv(
    I(httr::content(child_resp, as = "text", encoding = "UTF-8")),
    col_types = readr::cols(.default = "c"),
    show_col_types = FALSE
  )
  snap_date <- max(child_new$report_date, na.rm = TRUE)
  if (!is.na(snap_date) && nrow(child_new) > 0) {
    vroom::vroom_write(
      child_new,
      sprintf("raw/va_childhood_immunization_%s.csv.gz", snap_date),
      delim = ","
    )
  }
} else {
  warning("VDH childhood immunization download failed; using stored snapshots")
}

child_files <- sort(list.files(
  "raw", "^va_childhood_immunization_.*\\.csv\\.gz$", full.names = TRUE
))
child_raw_state <- list(hashes = unname(tools::md5sum(child_files)))

if (length(child_files) &&
    !identical(process$child_raw_state, child_raw_state)) {

  child_raw <- bind_rows(lapply(child_files, function(f) {
    vroom::vroom(f, delim = ",", show_col_types = FALSE,
                 col_types = vroom::cols(.default = "c"))
  })) %>%
    distinct()

  # VDH measure text (after the age prefix) -> column stem
  measure_map <- tibble::tribble(
    ~measure_text,                        ~stem,
    "at least one dose of MMR",           "mmr",
    "with a completed series of MMR",     "mmr_2dose",
    "at least one dose of Varicella",     "varicella",
    "with a completed series of Varicella", "varicella_2dose",
    "at least one dose of HepA",          "hepa",
    "with a completed series of HepA",    "hepa_2dose",
    "with a birth dose of HepB",          "hepb_birthdose",
    "with a completed series of HepB",    "hepb",
    "with a completed series of Hib",     "hib",
    "with a completed series of PCV",     "pcv",
    "with a completed series of Rotavirus", "rotavirus",
    "with at least four doses of DTAP",   "dtap",
    "with a completed series of DTAP",    "dtap_utd",
    "with at least three doses of Polio", "polio",
    "with a completed series of Polio",   "polio_utd"
  )

  child_long <- child_raw %>%
    mutate(
      age_n = stringr::str_match(age_group, "^([0-9]+) year olds")[, 2],
      age = paste(age_n, "Years"),
      measure_text = stringr::str_squish(
        sub("^[0-9]+ year olds ", "", age_group)
      )
    ) %>%
    left_join(measure_map, by = "measure_text")

  unmapped <- unique(child_long$age_group[is.na(child_long$stem)])
  if (length(unmapped)) {
    warning("Unmapped VDH childhood measures dropped: ",
            paste(unmapped, collapse = "; "))
  }

  child_long <- child_long %>%
    filter(!is.na(stem), !is.na(age_n)) %>%
    mutate(
      # VDH top-codes rates at ">=95"; stored as 95 (see measure_info)
      rate = suppressWarnings(as.numeric(
        ifelse(grepl(">=", immunization_rate), "95", immunization_rate)
      )),
      count = suppressWarnings(as.numeric(immunization_count)),
      time = format(as.Date(report_date), "%Y-%m-%d")
    )

  # Locality names -> FIPS. VDH uses bare names ("Accomack", "Alexandria"),
  # adds "County"/"City" only where a county and city share a name, and
  # uses bare "Roanoke" for Roanoke city.
  va_fips <- vroom::vroom(
    "../../resources/all_fips.csv.gz", show_col_types = FALSE,
    col_types = list(geography = "c")
  ) %>%
    filter(nchar(geography) == 5, substr(geography, 1, 2) == "51") %>%
    mutate(
      is_city = grepl(" city$", geography_name),
      base = sub(" (County|city)$", "", geography_name)
    ) %>%
    group_by(base) %>%
    mutate(
      locality = if (n() > 1) {
        paste(base, ifelse(is_city, "City", "County"))
      } else base
    ) %>%
    ungroup() %>%
    select(geography, locality)
  va_fips <- bind_rows(
    va_fips,
    tibble::tibble(locality = "Roanoke", geography = "51770")
  )

  child_geo <- child_long %>%
    filter(
      geographic_type == "Locality",
      geographic_variable != "Not Reported"
    ) %>%
    left_join(va_fips, by = c("geographic_variable" = "locality")) %>%
    mutate(geography = ifelse(geographic_variable == "All", "51", geography))

  bad_loc <- unique(child_geo$geographic_variable[is.na(child_geo$geography)])
  if (length(bad_loc)) {
    warning("Unmatched VDH localities dropped: ", paste(bad_loc, collapse = ", "))
  }

  to_wide <- function(d, id_cols) {
    d %>%
      select(all_of(id_cols), stem, rate, count) %>%
      tidyr::pivot_wider(
        names_from = stem,
        values_from = c(rate, count),
        names_glue = "iis_{stem}_{.value}"
      )
  }

  data_child <- child_geo %>%
    filter(!is.na(geography), is.na(demographics_type) | demographics_type == "") %>%
    to_wide(c("geography", "time", "age")) %>%
    arrange(geography, time, age)

  data_child_demo <- child_geo %>%
    filter(geography == "51", demographics_type %in% c("Race and Ethnicity", "Sex")) %>%
    mutate(
      race_ethnicity = ifelse(demographics_type == "Race and Ethnicity",
                              demographics_variable, "Overall"),
      sex = ifelse(demographics_type == "Sex", demographics_variable, "Overall")
    ) %>%
    to_wide(c("geography", "time", "age", "race_ethnicity", "sex")) %>%
    arrange(time, age, race_ethnicity, sex)

  # Fixed column order: rate then count for each stem in measure_map order
  val_cols <- as.vector(rbind(
    paste0("iis_", measure_map$stem, "_rate"),
    paste0("iis_", measure_map$stem, "_count")
  ))
  data_child <- data_child %>%
    select(geography, time, age, any_of(val_cols))
  data_child_demo <- data_child_demo %>%
    select(geography, time, age, race_ethnicity, sex, any_of(val_cols))

  vroom::vroom_write(data_child, "standard/data_childhood.csv.gz", delim = ",")
  vroom::vroom_write(
    data_child_demo, "standard/data_childhood_demographic.csv.gz", delim = ","
  )

  process$child_raw_state <- child_raw_state
  dcf::dcf_process_record(updated = process)
}
