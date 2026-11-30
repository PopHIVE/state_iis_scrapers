# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ct -> schoolvax/schoolvax_ct)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Connecticut Department of Public Health (CT DPH) School Immunization Survey of enrolled Pre-K, Kindergarten, and Grade 7 students by county/planning region and statewide, distinct from population-level CT WiZ IIS registry data.
# =============================================================================
# Connecticut DPH Annual School Immunization & Exemption Survey Ingestion
# Source: CT Open Data (Socrata data.ct.gov) School Immunization & Exemption Rates
#   County / Planning Region (2012-present): https://data.ct.gov/resource/8kid-pp5k.csv
#   Statewide (2012-present):                https://data.ct.gov/resource/rsry-2bcn.csv
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(readr)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Connecticut FIPS lookup (State = "09", 8 legacy counties + 9 planning regions)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ct_fips <- all_fips %>%
  filter(state == "CT", nchar(geography) == 5) %>%
  mutate(
    geo_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, geo_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_socrata_csv <- function(url) {
  r <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(r)
  readr::read_csv(I(httr::content(r, as = "text", encoding = "UTF-8")),
                  col_types = cols(.default = "c"), show_col_types = FALSE)
}

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

cat("Fetching Connecticut School Immunization & Exemption datasets from data.ct.gov...\n")
raw_ct_co <- fetch_socrata_csv("https://data.ct.gov/resource/8kid-pp5k.csv?$limit=50000")
raw_ct_st <- fetch_socrata_csv("https://data.ct.gov/resource/rsry-2bcn.csv?$limit=50000")

vroom::vroom_write(raw_ct_co, "raw/ct_school_county_8kid_pp5k.csv.gz", delim = ",")
vroom::vroom_write(raw_ct_st, "raw/ct_school_state_rsry_2bcn.csv.gz", delim = ",")
cat("  CT School County rows:", nrow(raw_ct_co), "| State rows:", nrow(raw_ct_st), "\n")

vax_slug <- function(v) {
  v_up <- toupper(str_squish(v))
  case_when(
    v_up == "ALL"                ~ "all_req",
    v_up == "DTAP"               ~ "dtap",
    v_up == "POLIO"              ~ "polio",
    v_up == "MMR"                ~ "mmr",
    v_up %in% c("HEPB", "HEP B") ~ "hepb",
    v_up %in% c("HEPA", "HEP A") ~ "hepa",
    v_up == "VARICELLA"          ~ "varicella",
    v_up == "TDAP"               ~ "tdap",
    v_up == "MCV"                ~ "meningococcal",
    v_up == "FLU"                ~ "flu",
    TRUE ~ NA_character_
  )
}

norm_grade <- function(g) {
  g_up <- toupper(str_squish(g))
  case_when(
    g_up %in% c("K", "KINDERGARTEN")          ~ "Kindergarten",
    g_up %in% c("7TH", "7", "GRADE 7")        ~ "Grade 7",
    g_up %in% c("PRE-K", "PREK", "PRESCHOOL") ~ "Pre-K",
    TRUE ~ str_squish(g)
  )
}

co_mapped <- raw_ct_co %>%
  mutate(
    geo_clean = county_equivalent %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove("\\s+PLANNING\\s+REGION$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  left_join(ct_fips, by = "geo_clean") %>%
  filter(!is.na(geography)) %>%
  mutate(total_vaccinated_count = NA_character_)

st_mapped <- raw_ct_st %>%
  filter(toupper(str_squish(school_type)) == "ALL") %>%
  mutate(geography = "09")

both_sch <- bind_rows(co_mapped, st_mapped) %>%
  mutate(
    start_yr = suppressWarnings(as.integer(substr(school_year, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = norm_grade(grade),
    slug = vax_slug(vaccine_series),
    enr = suppressWarnings(as.numeric(total_enrollment_count)),
    vax_cnt = suppressWarnings(as.numeric(total_vaccinated_count)),
    vax_pct = scale_pct(percentage_vaccinated),
    rel_cnt = suppressWarnings(as.numeric(religious_exemption_count)),
    rel_pct = scale_pct(percentage_religious_exemption),
    med_cnt = suppressWarnings(as.numeric(medical_exemption_count)),
    med_pct = scale_pct(percentage_medical_exemption)
  ) %>%
  filter(!is.na(start_yr), !is.na(slug))

sch_meta <- both_sch %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = max(enr, na.rm = TRUE),
    schoolvax_total_exempt_med_count = max(med_cnt, na.rm = TRUE),
    schoolvax_total_exempt_med_rate  = max(med_pct, na.rm = TRUE),
    schoolvax_total_exempt_rel_count = max(rel_cnt, na.rm = TRUE),
    schoolvax_total_exempt_rel_rate  = max(rel_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(c(enrollment, starts_with("schoolvax_")), ~ ifelse(is.infinite(.x), NA_real_, .x)),
    schoolvax_total_exempt_rate = ifelse(
      !is.na(schoolvax_total_exempt_med_rate) & !is.na(schoolvax_total_exempt_rel_rate),
      round(schoolvax_total_exempt_med_rate + schoolvax_total_exempt_rel_rate, 2),
      NA_real_
    )
  )

sch_vax_long <- bind_rows(
  both_sch %>% filter(!is.na(vax_pct)) %>% transmute(geography, time, age, col = paste0("schoolvax_", slug, "_rate"), val = vax_pct),
  both_sch %>% filter(!is.na(vax_cnt)) %>% transmute(geography, time, age, col = paste0("schoolvax_", slug, "_count"), val = vax_cnt)
)

data_school <- sch_vax_long %>%
  group_by(geography, time, age, col) %>%
  summarise(val = round(mean(val, na.rm = TRUE), 2), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  left_join(sch_meta, by = c("geography", "time", "age")) %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  county_rows = nrow(raw_ct_co),
  state_rows = nrow(raw_ct_st),
  hash = digest::digest(list(raw_ct_co, raw_ct_st))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Connecticut DPH School Immunization Survey ingestion complete!\n")
