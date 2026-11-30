# =============================================================================
# Michigan Care Improvement Registry (MCIR) Immunization Data Ingestion
# Source 1: MDHHS County & Statewide Quarterly MCIR Immunization Report Cards (.xlsx)
#   https://www.michigan.gov/mdhhs/adult-child-serv/childrenfamilies/immunizations/data-statistics/countyimmsreportcards
# Source 2: MDHHS Active Weekly MCIR Seasonal Respiratory Immunizations (.xlsx)
#   https://www.michigan.gov/mdhhs/keep-mi-healthy/infectious-diseases/seasonal-respiratory-viruses/respiratory-disease-reports
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(readxl)
library(xml2)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Michigan FIPS lookup (State = "26", 83 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
mi_fips <- all_fips %>%
  filter(state == "MI", nchar(geography) == 5) %>%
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

download_xlsx <- function(url, dest) {
  resp <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::write_disk(dest, overwrite = TRUE), httr::timeout(120))
  httr::stop_for_status(resp)
  dest
}

# =============================================================================
# PART 1: MCIR All-County Report Card + Statewide 8-Quarter Trend
# =============================================================================
cat("Downloading Michigan MCIR All-County & Statewide Report Card workbooks...\n")
all_rc_url <- "https://www.michigan.gov/mdhhs/-/media/Project/Websites/mdhhs/Adult-and-Childrens-Services/Children-and-Families/Immunization-Information/County-Immunizations-Report-Card/Report_card_All_data.xlsx"
st_rc_url  <- "https://www.michigan.gov/mdhhs/-/media/Project/Websites/mdhhs/Adult-and-Childrens-Services/Children-and-Families/Immunization-Information/LHD/Immunization-Report-Cards/State_Level_ReportCard.xlsx"

rc_path <- download_xlsx(all_rc_url, "raw/mi_report_card_all_data.xlsx")
st_path <- download_xlsx(st_rc_url,  "raw/mi_state_level_report_card.xlsx")

# Extract exact "as of" date from State Page 1
st_p1 <- suppressMessages(readxl::read_excel(st_path, sheet = "State Page 1", col_names = FALSE))
p1_txt <- paste(unlist(st_p1[1:6, ]), collapse = " ")
asof_m <- str_match(p1_txt, "(?i)as of\\s*:?\\s*([A-Za-z]+\\s+[0-9]{1,2},\\s*20[0-9]{2})")[, 2]
rc_date <- if (!is.na(asof_m)) as.character(as.Date(asof_m, format = "%B %d, %Y")) else sprintf("%s-06-30", format(Sys.Date(), "%Y"))
cat("  MCIR Report Card as-of date:", rc_date, "\n")

pop_sh <- suppressMessages(readxl::read_excel(rc_path, sheet = "Population", col_types = "text")) %>%
  transmute(
    cnty_up = str_remove_all(toupper(str_squish(cntyname)), "[^A-Z0-9 ]"),
    pop_child = suppressWarnings(as.numeric(MCIR_zero_19)),
    pop_adult = suppressWarnings(as.numeric(MCIR_y20plus))
  )

map_mi_geo <- function(df, wt_type = "child") {
  df %>%
    mutate(cnty_up = str_remove_all(toupper(str_squish(cntyname)), "[^A-Z0-9 ]")) %>%
    left_join(pop_sh, by = "cnty_up") %>%
    mutate(
      wt = ifelse(wt_type == "adult", coalesce(pop_adult, 1), coalesce(pop_child, 1)),
      cnty_lookup = case_when(
        cnty_up %in% c("DETROIT", "DETROIT CITY", "CITY OF DETROIT", "WAYNE") ~ "WAYNE",
        cnty_up %in% c("ST CLAIR", "SAINT CLAIR")   ~ "ST CLAIR",
        cnty_up %in% c("ST JOSEPH", "SAINT JOSEPH") ~ "ST JOSEPH",
        TRUE ~ cnty_up
      )
    ) %>%
    left_join(mi_fips, by = c("cnty_lookup" = "county_clean")) %>%
    mutate(
      geography = ifelse(cnty_up %in% c("MICHIGAN", "STATE", "STATEWIDE", "TOTAL"), "26", geography)
    ) %>%
    filter(!is.na(geography))
}

# Helper to pivot MCIR coverage sheet and combine Detroit + Wayne by MCIR population weight + compute State if missing
extract_mcir_sheet <- function(sheet_name, age_label, col_map, wt_type = "child") {
  sh <- suppressMessages(readxl::read_excel(rc_path, sheet = sheet_name, col_types = "text"))
  mapped <- map_mi_geo(sh, wt_type = wt_type)
  keep_cols <- intersect(names(col_map), names(mapped))

  long_co <- mapped %>%
    select(geography, wt, all_of(keep_cols)) %>%
    pivot_longer(cols = all_of(keep_cols), names_to = "raw_col", values_to = "raw_val") %>%
    mutate(
      measure = unname(col_map[raw_col]),
      val = suppressWarnings(as.numeric(as.character(raw_val)))
    ) %>%
    filter(!is.na(val))

  co_agg <- long_co %>%
    filter(geography != "26") %>%
    group_by(geography, measure) %>%
    summarise(val = round(weighted.mean(val, wt, na.rm = TRUE), 2), .groups = "drop")

  st_agg <- if (any(long_co$geography == "26")) {
    long_co %>% filter(geography == "26") %>%
      group_by(geography, measure) %>%
      summarise(val = round(first(val), 2), .groups = "drop")
  } else {
    long_co %>%
      group_by(measure) %>%
      summarise(val = round(weighted.mean(val, wt, na.rm = TRUE), 2), .groups = "drop") %>%
      mutate(geography = "26")
  }

  bind_rows(co_agg, st_agg) %>%
    mutate(time = rc_date, age = age_label)
}

child_map <- c(
  "covg4313314" = "iis_7series_rate",
  "covgDTaP"    = "iis_dtap_rate",
  "covgpolio"   = "iis_polio_rate",
  "covgmmr"     = "iis_mmr_rate",
  "covghib"     = "iis_hib_rate",
  "covghepb"    = "iis_hepb_rate",
  "covgvar"     = "iis_varicella_rate",
  "covgHepA"    = "iis_hepa_rate",
  "covgPCV7"    = "iis_pcv_rate",
  "covgBirth"   = "iis_hepb_birth_rate",
  "covgRota"    = "iis_rotavirus_rate"
)

adol_map <- c(
  "covg1323213" = "iis_adol_series_rate",
  "Tdapcovg"    = "iis_tdap_rate",
  "poliocovg"   = "iis_polio_rate",
  "mmrcovg"     = "iis_mmr_rate",
  "HepBcovg"    = "iis_hepb_rate",
  "Varcovg"     = "iis_varicella_rate",
  "MCVcovg"     = "iis_meningococcal_rate",
  "MenBcovg"    = "iis_menb_rate",
  "HPVcovg"     = "iis_hpv_rate",
  "HPVcovg_F"   = "iis_hpv_female_rate",
  "HPVcovg_M"   = "iis_hpv_male_rate"
)

adult_map <- c(
  "covgpneumo"    = "iis_pneumococcal_rate",
  "covgTdap"      = "iis_tdap_rate",
  "covgzoster"    = "iis_zoster_rate",
  "covgHepBAdult" = "iis_hepb_rate",
  "covgHPVAdult"  = "iis_hpv_rate"
)

routine_long <- bind_rows(
  extract_mcir_sheet("Child_Covg", "19-35 Months", child_map, "child"),
  extract_mcir_sheet("Adol_Covg",  "13-17 Years",  adol_map,  "child"),
  extract_mcir_sheet("Adult_Covg", "Adults",       adult_map, "adult")
)

# Also extract Statewide 8-Quarter Historical Trends from State Page 2
st_p2 <- suppressMessages(readxl::read_excel(st_path, sheet = "State Page 2", col_names = FALSE, col_types = "text"))
q_hdr <- as.character(st_p2[5, ])
q_cols <- which(grepl("^20[0-9]{2}\\s*Q[1-4]$", str_squish(q_hdr)))
qtr_to_date <- function(q_str) {
  m <- str_match(str_squish(q_str), "^(20[0-9]{2})\\s*Q([1-4])$")
  sfx <- c("1" = "-03-31", "2" = "-06-30", "3" = "-09-30", "4" = "-12-31")[m[, 3]]
  paste0(m[, 2], sfx)
}
st_trend_rows <- list()
if (length(q_cols) > 0) {
  p2_map <- list(
    "4313314*"           = c("19-35 Months", "iis_7series_rate"),
    "1323213**"          = c("13-17 Years",  "iis_adol_series_rate"),
    "HPV Complete (F)"   = c("13-17 Years",  "iis_hpv_female_rate"),
    "HPV Complete (M)"   = c("13-17 Years",  "iis_hpv_male_rate"),
    "1+ Tdap (19-64yrs)" = c("Adults",       "iis_tdap_rate"),
    "Zoster (50yrs+)"    = c("Adults",       "iis_zoster_rate"),
    "1+ Pneumo (50yrs+)" = c("Adults",       "iis_pneumococcal_rate")
  )
  for (r_idx in 6:min(20, nrow(st_p2))) {
    ser_nm <- str_squish(as.character(st_p2[[2]][r_idx]))
    if (!is.na(ser_nm) && ser_nm %in% names(p2_map)) {
      age_lbl <- p2_map[[ser_nm]][1]
      meas_nm <- p2_map[[ser_nm]][2]
      for (qc in q_cols) {
        v_num <- suppressWarnings(as.numeric(as.character(st_p2[[qc]][r_idx])))
        if (!is.na(v_num)) {
          st_trend_rows[[length(st_trend_rows) + 1L]] <- tibble(
            geography = "26",
            time = qtr_to_date(q_hdr[qc]),
            age = age_lbl,
            measure = meas_nm,
            val = round(v_num, 2)
          )
        }
      }
    }
  }
}

data_routine <- bind_rows(routine_long, bind_rows(st_trend_rows)) %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: Active Weekly MCIR Seasonal Respiratory Workbook (COVID, Flu, RSV)
# =============================================================================
cat("Discovering latest Michigan MCIR seasonal respiratory workbook...\n")
resp_idx_url <- "https://www.michigan.gov/mdhhs/keep-mi-healthy/infectious-diseases/seasonal-respiratory-viruses/respiratory-disease-reports"
idx_resp <- httr::GET(resp_idx_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(45))
httr::stop_for_status(idx_resp)
idx_html <- httr::content(idx_resp, as = "text", encoding = "UTF-8")
hrefs <- xml2::xml_attr(xml2::xml_find_all(xml2::read_html(idx_html), "//a[@href]"), "href")
resp_hrefs <- unique(hrefs[grepl("respimms.*\\.xlsx", hrefs, ignore.case = TRUE)])
if (length(resp_hrefs) == 0) {
  resp_url <- "https://www.michigan.gov/mdhhs/-/media/Project/Websites/mdhhs/Keeping-Michigan-Healthy/Chronic-Disease/Seasonal-Respiratory-Viruses/respimms_2026-27_20261114.xlsx"
} else {
  h1 <- resp_hrefs[1]
  resp_url <- if (grepl("^https?://", h1)) h1 else paste0("https://www.michigan.gov", h1)
}

resp_path <- download_xlsx(resp_url, "raw/mi_respimms_current.xlsx")
resp_sheets <- setdiff(readxl::excel_sheets(resp_path), "Read Me")

parse_excel_date <- function(x) {
  x_chr <- str_squish(as.character(x))
  ifelse(
    grepl("^[0-9]{5}(\\.[0-9]+)?$", x_chr),
    as.character(as.Date(suppressWarnings(as.numeric(x_chr)), origin = "1899-12-30")),
    substr(x_chr, 1, 10)
  )
}

resp_dfs <- list()
for (sh_nm in resp_sheets) {
  df_s <- suppressMessages(readxl::read_excel(resp_path, sheet = sh_nm, col_types = "text"))
  if (nrow(df_s) == 0) next
  df_s$Week_End_ISO <- parse_excel_date(df_s$Week_End_Date)
  is_state <- grepl("Statewide", sh_nm, ignore.case = TRUE)
  if (!is_state) {
    valid_wks <- df_s$Week_End_ISO[!is.na(df_s$Cumulative) & nzchar(df_s$Cumulative) & df_s$Cumulative != "."]
    if (length(valid_wks) > 0) {
      max_wk <- max(valid_wks, na.rm = TRUE)
      df_s <- df_s %>% filter(Week_End_ISO == max_wk)
    }
  }
  resp_dfs[[length(resp_dfs) + 1L]] <- df_s
}

raw_resp <- bind_rows(resp_dfs)
resp_slug_map <- c(
  "COVID-19"   = "covid",
  "Influenza"  = "flu",
  "RSV-Infant" = "rsv_infant",
  "RSV-50+"    = "rsv"
)

resp_cleaned <- raw_resp %>%
  mutate(
    cnty_up = str_remove_all(toupper(str_squish(Geography)), "[^A-Z0-9 ]"),
    cnty_lookup = case_when(
      cnty_up %in% c("DETROIT", "DETROIT CITY", "CITY OF DETROIT", "WAYNE") ~ "WAYNE",
      cnty_up %in% c("ST CLAIR", "SAINT CLAIR")   ~ "ST CLAIR",
      cnty_up %in% c("ST JOSEPH", "SAINT JOSEPH") ~ "ST JOSEPH",
      TRUE ~ cnty_up
    ),
    time = Week_End_ISO,
    season = ifelse(is.na(Season) | !nzchar(str_squish(Season)), "Cumulative (2023+)", str_squish(Season)),
    age = ifelse(is.na(demographic) | demographic %in% c("", "Total"), "All", str_squish(demographic)),
    slug = resp_slug_map[str_squish(Vaccine_Type)],
    pop  = suppressWarnings(as.numeric(Population)),
    cum  = suppressWarnings(as.numeric(Cumulative)),
    cvg  = suppressWarnings(as.numeric(Cumulative_Cvg))
  ) %>%
  left_join(mi_fips, by = c("cnty_lookup" = "county_clean")) %>%
  mutate(geography = ifelse(Geography_Type == "Statewide" | cnty_up == "MICHIGAN", "26", geography)) %>%
  filter(!is.na(geography), !is.na(time), grepl("^20[0-9]{2}-[0-9]{2}-[0-9]{2}$", time), !is.na(slug)) %>%
  group_by(geography, time, season, age, slug) %>%
  summarise(
    pop = sum(pop, na.rm = TRUE),
    cum = if (all(is.na(cum))) NA_real_ else sum(cum, na.rm = TRUE),
    rate = if (all(is.na(cvg))) NA_real_ else if (n() > 1 && sum(pop, na.rm = TRUE) > 0 && !all(is.na(cum))) round(sum(cum, na.rm = TRUE) / sum(pop, na.rm = TRUE) * 100, 2) else round(first(na.omit(cvg)), 2),
    .groups = "drop"
  )

resp_long <- bind_rows(
  resp_cleaned %>% filter(!is.na(rate)) %>% transmute(geography, time, season, age, col = paste0("iis_", slug, "_rate"), val = rate),
  resp_cleaned %>% filter(!is.na(cum))  %>% transmute(geography, time, season, age, col = paste0("iis_", slug, "_count"), val = cum),
  resp_cleaned %>% filter(!is.na(pop) & pop > 0) %>% transmute(geography, time, season, age, col = paste0("iis_", slug, "_pop"), val = pop)
)

data_resp <- resp_long %>%
  group_by(geography, time, season, age, col) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, season, age)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(data_routine, data_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Michigan MCIR ingestion complete!\n")
