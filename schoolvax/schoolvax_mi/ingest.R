# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_mi -> schoolvax/schoolvax_mi)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Michigan IP-100/IP-101 School and Childcare Immunization Compliance and Waiver Reporting submitted by schools and childcare centers via MCIR/SIRS, distinct from population-level MCIR IIS cohort coverage.
# =============================================================================
# Michigan Annual IP-100/IP-101 School & Childcare Compliance and Waiver Ingestion
# Source: MDHHS County Immunization Report Card Workbook (ChildCare & Schools sheets)
#   https://www.michigan.gov/mdhhs/adult-child-serv/childrenfamilies/immunizations/data-statistics/countyimmsreportcards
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

ua_str   <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Downloading Michigan Report Card workbook (ChildCare & Schools IP-100/IP-101)...\n")
all_rc_url <- "https://www.michigan.gov/mdhhs/-/media/Project/Websites/mdhhs/Adult-and-Childrens-Services/Children-and-Families/Immunization-Information/County-Immunizations-Report-Card/Report_card_All_data.xlsx"
rc_path <- "raw/mi_report_card_all_data.xlsx"
resp <- httr::GET(all_rc_url, httr_cfg, httr::user_agent(ua_str), httr::write_disk(rc_path, overwrite = TRUE), httr::timeout(120))
httr::stop_for_status(resp)

rc_date <- sprintf("%s-06-30", format(Sys.Date(), "%Y"))

pop_sh <- suppressMessages(readxl::read_excel(rc_path, sheet = "Population", col_types = "text")) %>%
  transmute(
    cnty_up = str_remove_all(toupper(str_squish(cntyname)), "[^A-Z0-9 ]"),
    pop_child = suppressWarnings(as.numeric(MCIR_zero_19))
  )

map_mi_geo <- function(df) {
  df %>%
    mutate(cnty_up = str_remove_all(toupper(str_squish(cntyname)), "[^A-Z0-9 ]")) %>%
    left_join(pop_sh, by = "cnty_up") %>%
    mutate(
      wt = coalesce(pop_child, 1),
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

extract_school_sheet <- function(sheet_name, age_label, col_map) {
  sh <- suppressMessages(readxl::read_excel(rc_path, sheet = sheet_name, col_types = "text"))
  mapped <- map_mi_geo(sh)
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

cc_long <- extract_school_sheet("ChildCare", "Child Care", c(
  "cc_complete" = "schoolvax_all_req_rate",
  "cc_waiv"     = "schoolvax_total_exempt_rate"
))

sch_long <- bind_rows(
  extract_school_sheet("Schools", "School Entry (All)", c(
    "Percent_complete" = "schoolvax_all_req_rate",
    "waiv_Total"       = "schoolvax_total_exempt_rate"
  )),
  extract_school_sheet("Schools", "Kindergarten", c("waiv_K" = "schoolvax_total_exempt_rate")),
  extract_school_sheet("Schools", "Grade 7",      c("waiv_7" = "schoolvax_total_exempt_rate"))
)

data_school <- bind_rows(cc_long, sch_long) %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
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
cat("Michigan IP-100/IP-101 School & Childcare Survey ingestion complete!\n")
