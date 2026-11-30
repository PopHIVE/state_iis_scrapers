# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_me -> schoolvax/schoolvax_me)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported immunization compliance and exemption assessment across Maine schools (Kindergarten, Grade 7, and Grade 12), distinct from population-level Maine CDC ImmPact IIS registry data.
# =============================================================================
# Maine CDC Annual School Immunization Assessment Ingestion
# Source: Maine CDC Annual School Immunization Assessment (.xlsx)
#   https://www.maine.gov/dhhs/mecdc/infectious-disease/immunization/publications/index.shtml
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

# Load Maine FIPS lookup (State = "23", 16 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
me_fips <- all_fips %>%
  filter(state == "ME", nchar(geography) == 5) %>%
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

cat("Downloading Maine School Vaccination Rates workbook...\n")
sch_url  <- "https://www.maine.gov/dhhs/mecdc/sites/maine.gov.dhhs.mecdc/files/immunization-reports/2024-25%20School%20Vaccination%20Rates.xlsx"
sch_dest <- "raw/me_school_2024_25.xlsx"
r_sch <- httr::GET(sch_url, httr_cfg, httr::user_agent(ua_str), httr::write_disk(sch_dest, overwrite = TRUE), httr::timeout(60))
httr::stop_for_status(r_sch)

sh_me  <- suppressMessages(readxl::read_excel(sch_dest, col_names = FALSE, col_types = "text"))
dat_me <- sh_me[6:nrow(sh_me), ]

agg_me_grade <- function(col_indices, age_lbl, vax_names) {
  sub <- dat_me[, c(2, col_indices)]
  names(sub) <- c("County", "Assessed", "TotalExempt", "Medical", "Religious", "Philosophical", "Day90", "Missing", vax_names)
  sub_num <- sub %>%
    mutate(
      county_clean = str_remove_all(toupper(str_squish(County)), "[^A-Z0-9 ]"),
      county_clean = str_remove(county_clean, "\\s+COUNTY$"),
      enr = suppressWarnings(as.numeric(Assessed)),
      across(c(TotalExempt, Medical, Religious, Philosophical, all_of(vax_names)), ~ suppressWarnings(as.numeric(.x)))
    ) %>%
    left_join(me_fips, by = "county_clean") %>%
    filter(!is.na(geography), !is.na(enr), enr > 0)

  rollup <- function(df_g) {
    df_g %>%
      summarise(
        enrollment = sum(enr, na.rm = TRUE),
        schoolvax_total_exempt_rate      = round(weighted.mean(TotalExempt * 100, enr, na.rm = TRUE), 2),
        schoolvax_total_exempt_med_rate  = round(weighted.mean(Medical * 100, enr, na.rm = TRUE), 2),
        schoolvax_total_exempt_rel_rate  = round(weighted.mean(Religious * 100, enr, na.rm = TRUE), 2),
        schoolvax_total_exempt_phil_rate = round(weighted.mean(Philosophical * 100, enr, na.rm = TRUE), 2),
        across(all_of(vax_names), ~ round(weighted.mean(.x * 100, enr, na.rm = TRUE), 2)),
        .groups = "drop"
      )
  }

  bind_rows(
    sub_num %>% group_by(geography) %>% rollup(),
    sub_num %>% mutate(geography = "23") %>% group_by(geography) %>% rollup()
  ) %>%
    mutate(time = "2024-09-01", age = age_lbl)
}

kg_df  <- agg_me_grade(3:13,  "Kindergarten", c("schoolvax_dtap_rate", "schoolvax_polio_rate", "schoolvax_mmr_rate", "schoolvax_varicella_rate"))
g7_df  <- agg_me_grade(14:25, "Grade 7",      c("schoolvax_tdap_rate", "schoolvax_polio_rate", "schoolvax_mmr_rate", "schoolvax_varicella_rate", "schoolvax_meningococcal_rate"))
g12_df <- agg_me_grade(26:37, "Grade 12",     c("schoolvax_tdap_rate", "schoolvax_polio_rate", "schoolvax_mmr_rate", "schoolvax_varicella_rate", "schoolvax_meningococcal_rate"))

data_school <- bind_rows(kg_df, g7_df, g12_df) %>%
  mutate(across(starts_with("schoolvax_"), ~ ifelse(is.nan(.x), NA_real_, .x))) %>%
  relocate(geography, time, age, enrollment) %>%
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
cat("Maine CDC School Immunization Assessment ingestion complete!\n")
