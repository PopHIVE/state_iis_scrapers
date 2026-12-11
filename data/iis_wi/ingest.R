# =============================================================================
# Wisconsin IIS Data Ingestion
# Data from Wisconsin Immunization Registry (WIR), two WI DHS pages:
#   1. Adult Immunization Data -> standard/data.csv.gz
#      https://www.dhs.wisconsin.gov/immunization/adult-vaccine-data.htm
#   2. Child & Adolescent Immunization Data
#      -> standard/data_child_adolescent.csv.gz
#      -> standard/data_child_adolescent_demographic.csv.gz
#      https://www.dhs.wisconsin.gov/immunization/child-adolescent-vaccine-data.htm
# =============================================================================

library(dplyr)
library(tidyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# -----------------------------------------------------------------------------
# 1. Download raw data (4 CSV files, stored compressed as .csv.gz)
# -----------------------------------------------------------------------------
base_url <- paste0(
  "https://www.dhs.wisconsin.gov/immunization/"
)

files <- c(
  "statewide-adult-immunization-data.csv",
  "county-adult-immunization-data.csv",
  "region-adult-immunization-data.csv",
  "demographic-adult-immunization-data.csv"
)

gz_files <- paste0(files, ".gz")

for (i in seq_along(files)) {
  resp <- httr::GET(
    paste0(base_url, files[i]),
    httr::user_agent(
      "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"
    ),
    httr::timeout(60)
  )
  con <- gzfile(file.path("raw", gz_files[i]), "wb")
  writeBin(httr::content(resp, "raw"), con)
  close(con)
}

raw_hashes <- sapply(
  file.path("raw", gz_files), tools::md5sum
)
raw_state <- list(hashes = raw_hashes)

if (!identical(process$raw_state, raw_state)) {

  # -----------------------------------------------------------
  # 2. Load FIPS lookup
  # -----------------------------------------------------------
  all_fips <- vroom::vroom(
    "../../resources/all_fips.csv.gz",
    show_col_types = FALSE,
    col_types = list(geography = "c")
  )

  wi_county_fips <- all_fips %>%
    filter(
      nchar(geography) == 5,
      substr(geography, 1, 2) == "55"
    ) %>%
    select(geography, geography_name) %>%
    mutate(
      county_name = sub(" County$", "", geography_name)
    )

  # -----------------------------------------------------------
  # 3. Process county-level data
  # -----------------------------------------------------------
  county_raw <- vroom::vroom(
    "raw/county-adult-immunization-data.csv.gz",
    show_col_types = FALSE
  )

  county_data <- county_raw %>%
    mutate(
      pct = as.numeric(sub("%", "", Percent)),
      # Clean vaccine+age into column name
      vaccine_clean = tolower(
        gsub("[^a-zA-Z0-9]", "_", Vaccine)
      ),
      vaccine_clean = gsub("_+", "_", vaccine_clean),
      vaccine_clean = gsub("^_|_$", "", vaccine_clean),
      # Remap to canonical vaccine names
      vaccine_clean = dplyr::recode(
        vaccine_clean,
        "hpv_complete" = "hpv",
        "hepa_complete" = "hepa",
        "hepb_1" = "hepb_initiated",
        "hepb_complete" = "hepb",
        "pneumo_complete" = "pneumo",
        "td_or_tdap" = "tdap_any",
        "zoster_shingles_complete" = "zoster"
      ),
      age_clean = tolower(
        gsub("[^a-zA-Z0-9]", "_", Age)
      ),
      age_clean = gsub("_+", "_", age_clean),
      age_clean = gsub("^_|_$", "", age_clean),
      col_name = paste0(
        "iis_", vaccine_clean, "_rate"
      ),
      time = paste0(Year, "-12-31")
    ) %>%
    left_join(
      wi_county_fips,
      by = c("County" = "county_name")
    ) %>%
    filter(!is.na(geography)) %>%
    select(geography, time, age_clean, col_name, pct) %>%
    pivot_wider(
      names_from = col_name,
      values_from = pct
    ) %>%
    rename(age = age_clean)

  # -----------------------------------------------------------
  # 4. Process statewide data
  # -----------------------------------------------------------
  state_raw <- vroom::vroom(
    "raw/statewide-adult-immunization-data.csv.gz",
    show_col_types = FALSE
  )

  state_data <- state_raw %>%
    mutate(
      pct = as.numeric(sub("%", "", Percent)),
      vaccine_clean = tolower(
        gsub("[^a-zA-Z0-9]", "_", Vaccine)
      ),
      vaccine_clean = gsub("_+", "_", vaccine_clean),
      vaccine_clean = gsub("^_|_$", "", vaccine_clean),
      vaccine_clean = dplyr::recode(
        vaccine_clean,
        "hpv_complete" = "hpv",
        "hepa_complete" = "hepa",
        "hepb_1" = "hepb_initiated",
        "hepb_complete" = "hepb",
        "pneumo_complete" = "pneumo",
        "td_or_tdap" = "tdap_any",
        "zoster_shingles_complete" = "zoster"
      ),
      age_clean = tolower(
        gsub("[^a-zA-Z0-9]", "_", Age)
      ),
      age_clean = gsub("_+", "_", age_clean),
      age_clean = gsub("^_|_$", "", age_clean),
      col_name = paste0(
        "iis_", vaccine_clean, "_rate"
      ),
      time = paste0(Year, "-12-31"),
      geography = "55"
    ) %>%
    select(
      geography, time, age_clean, col_name, pct
    ) %>%
    pivot_wider(
      names_from = col_name,
      values_from = pct
    ) %>%
    rename(age = age_clean)

  # -----------------------------------------------------------
  # 5. Combine and write
  # -----------------------------------------------------------
  data_standard <- bind_rows(state_data, county_data) %>%
    select(geography, time, age, everything())

  vroom::vroom_write(
    data_standard,
    "standard/data.csv.gz",
    delim = ","
  )

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}

# =============================================================================
# Source 2: Child & adolescent immunization data (WIR)
# https://www.dhs.wisconsin.gov/immunization/child-adolescent-vaccine-data.htm
#
# - Statewide + county coverage, annual, 24-month-olds and adolescents.
# - Statewide demographic breakdown (race, ethnicity, sex, social
#   vulnerability), latest year only.
# - The regional file (5 WI DHS public health regions, not FIPS geographies)
#   is not used; it is also served as an .xlsx despite its .csv name.
# - WIR expanded its denominator exclusion criteria in 2023; WI DHS states
#   that "data from 2023 and later is not comparable to previous years".
#   methodology_change_flag = 1 marks 2023+ values.
# =============================================================================

child_files <- c(
  "statewide-immunization-data.csv",
  "county-immunization-data.csv",
  "demographic-statewide-immunization-data.csv"
)
child_gz <- file.path("raw", paste0(child_files, ".gz"))

for (i in seq_along(child_files)) {
  resp <- httr::GET(
    paste0(base_url, child_files[i]),
    httr::user_agent(
      "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"
    ),
    httr::timeout(60)
  )
  httr::stop_for_status(resp, paste("download", child_files[i]))
  con <- gzfile(child_gz[i], "wb")
  writeBin(httr::content(resp, "raw"), con)
  close(con)
}

child_hashes <- unname(tools::md5sum(child_gz))

# process.json is read back as a list, so unlist before comparing
if (!identical(unlist(process$child_raw_state$hashes), child_hashes)) {

  # -----------------------------------------------------------
  # Helpers
  # -----------------------------------------------------------
  # WI DHS has published these files both as UTF-8 (with BOM) and as
  # Windows-1252, so detect the encoding. All columns read as character.
  read_wi_csv <- function(path) {
    con <- gzfile(path)
    txt <- readLines(con, warn = FALSE)
    close(con)
    if (all(validUTF8(txt))) {
      Encoding(txt) <- "UTF-8"
    } else {
      txt <- iconv(txt, "windows-1252", "UTF-8")
    }
    txt[1] <- sub("^\ufeff", "", txt[1])
    txt <- gsub("\u2013", "-", txt) # en dash in age labels
    d <- utils::read.csv(
      text = txt,
      check.names = FALSE,
      colClasses = "character",
      na.strings = ""
    )
    names(d) <- trimws(names(d))
    tibble::as_tibble(d)
  }

  # Fail loudly on labels we have not mapped, so new vaccines or
  # cohorts are noticed instead of producing undocumented columns
  map_or_stop <- function(x, map, what) {
    x <- trimws(x)
    unknown <- setdiff(unique(x), names(map))
    if (length(unknown)) {
      stop(
        "unrecognized WI ", what, ": ",
        paste(unknown, collapse = ", ")
      )
    }
    unname(map[x])
  }

  child_age_map <- c(
    "24-month olds" = "24 Months",
    "13 year olds" = "13 Years",
    "13-18 year olds" = "13-18 Years",
    "17-18 year olds" = "17-18 Years",
    "18 year olds" = "18 Years"
  )

  child_vaccine_map <- c(
    "Child series (4:3:1:3:3:1:4)" = "iis_7series_rate",
    "DTaP (4)" = "iis_dtap_rate",
    "Polio (3)" = "iis_polio_rate",
    "MMR (1)" = "iis_mmr_rate",
    "Hib (3)" = "iis_hib_rate",
    "HepB (3)" = "iis_hepb_rate",
    "Var (1)" = "iis_varicella_rate",
    "PCV (4)" = "iis_pcv_rate",
    "HepA (1)" = "iis_hepa_1dose_rate",
    "HepA (2)" = "iis_hepa_rate",
    "Rota Complete" = "iis_rotavirus_rate",
    "HPV (1)" = "iis_hpv_1dose_rate",
    "HPV Complete" = "iis_hpv_rate",
    "Tdap (1)" = "iis_tdap_rate",
    "Mening ACWY (1)" = "iis_meningococcal_1dose_rate",
    "Mening ACWY UTD" = "iis_meningococcal_rate",
    "Mening B (1)" = "iis_menb_1dose_rate",
    "Mening B (2)" = "iis_menb_rate"
  )

  # Long format: one row per id + measure
  tidy_child <- function(d) {
    d %>%
      mutate(
        age = map_or_stop(Age, child_age_map, "age cohort"),
        measure = map_or_stop(vaccine, child_vaccine_map, "vaccine"),
        value = as.numeric(sub("%", "", Percent, fixed = TRUE)),
        time = paste0(Year, "-12-31"),
        methodology_change_flag = as.integer(as.integer(Year) >= 2023)
      )
  }

  # Wide format: one column per measure; drops rows with no values
  widen_child <- function(d, id_cols) {
    dups <- d %>%
      count(across(all_of(c(id_cols, "measure")))) %>%
      filter(n > 1)
    if (nrow(dups)) {
      stop("duplicate WI child/adolescent rows: ", nrow(dups))
    }
    d %>%
      filter(!is.na(value)) %>%
      select(all_of(c(id_cols, "measure", "value"))) %>%
      pivot_wider(names_from = measure, values_from = value) %>%
      select(all_of(id_cols), any_of(unname(child_vaccine_map))) %>%
      arrange(across(all_of(id_cols)))
  }

  # -----------------------------------------------------------
  # County FIPS lookup (raw county names vary in case, e.g.
  # "Fond du Lac" / "Fond Du Lac", so match case-insensitively)
  # -----------------------------------------------------------
  wi_county_lookup <- vroom::vroom(
    "../../resources/all_fips.csv.gz",
    show_col_types = FALSE,
    col_types = list(geography = "c")
  ) %>%
    filter(
      nchar(geography) == 5,
      substr(geography, 1, 2) == "55"
    ) %>%
    transmute(
      geography,
      county_key = tolower(sub(" County$", "", geography_name))
    )

  # -----------------------------------------------------------
  # Statewide + county coverage
  # -----------------------------------------------------------
  child_state <- read_wi_csv(child_gz[1]) %>%
    tidy_child() %>%
    mutate(geography = "55")

  child_county <- read_wi_csv(child_gz[2]) %>%
    tidy_child() %>%
    mutate(county_key = tolower(trimws(County))) %>%
    left_join(wi_county_lookup, by = "county_key")

  unmatched <- unique(child_county$County[is.na(child_county$geography)])
  if (length(unmatched)) {
    warning(
      "dropping unmatched WI counties: ",
      paste(unmatched, collapse = ", ")
    )
  }

  child_data <- bind_rows(
    child_state,
    filter(child_county, !is.na(geography))
  ) %>%
    widen_child(c("geography", "time", "age", "methodology_change_flag"))

  vroom::vroom_write(
    child_data,
    "standard/data_child_adolescent.csv.gz",
    delim = ","
  )

  # -----------------------------------------------------------
  # Statewide demographic breakdown
  # Columns are named "<vaccine>: <cohort>" (e.g.,
  # "HPV (1): 13 year olds"); the cohort is also in the Age column.
  # Header names carry footnote digits ("Category1",
  # "Year (Demographics)1"), so match them by prefix.
  # -----------------------------------------------------------
  demo_raw <- read_wi_csv(child_gz[3])
  year_col <- grep("^Year", names(demo_raw), value = TRUE)[1]
  category_col <- grep("^Category", names(demo_raw), value = TRUE)[1]
  id_names <- c(
    "Row", "Population", "Age", "Sub Category", year_col, category_col
  )

  demo_long <- demo_raw %>%
    rename(
      Year = all_of(year_col),
      category = all_of(category_col),
      group = `Sub Category`
    ) %>%
    pivot_longer(
      all_of(setdiff(names(demo_raw), id_names)),
      names_to = "vaccine",
      values_to = "Percent"
    ) %>%
    filter(!is.na(Percent)) %>%
    # strip the ": <cohort>" suffix only; "Child series (4:3:1:...)"
    # contains colons of its own
    mutate(vaccine = sub(":\\s*[^:]*olds$", "", vaccine)) %>%
    tidy_child()

  unknown_categories <- setdiff(
    unique(demo_long$category),
    c("Race", "Ethnicity", "Sex", "Social Vulnerability Index")
  )
  if (length(unknown_categories)) {
    stop(
      "unrecognized WI demographic category: ",
      paste(unknown_categories, collapse = ", ")
    )
  }

  demo_data <- demo_long %>%
    mutate(
      geography = "55",
      # "AI/AN*" and "Asian**" carry footnote markers WI DHS does
      # not define on the page; drop them
      group = trimws(gsub("*", "", group, fixed = TRUE)),
      race_ethnicity = if_else(
        category %in% c("Race", "Ethnicity"),
        if_else(group == "AI/AN", "AIAN", group),
        "Overall"
      ),
      sex = if_else(category == "Sex", group, "Overall"),
      social_vulnerability = if_else(
        category == "Social Vulnerability Index", group, "Overall"
      )
    ) %>%
    widen_child(c(
      "geography", "time", "age", "race_ethnicity", "sex",
      "social_vulnerability", "methodology_change_flag"
    ))

  vroom::vroom_write(
    demo_data,
    "standard/data_child_adolescent_demographic.csv.gz",
    delim = ","
  )

  process$child_raw_state <- list(hashes = child_hashes)
  dcf::dcf_process_record(updated = process)
}
