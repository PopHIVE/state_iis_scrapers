# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_sd -> schoolvax/schoolvax_sd)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual South Dakota Department of Health (SD DOH) School Immunization Audit / Survey (Kindergarten and Grade 6 by county), distinct from population-level SDIIS registry surveillance.
# =============================================================================
# South Dakota SD DOH Annual School Immunization Audit / Survey Ingestion
# Source: SD DOH School Immunization Dashboard (Power BI US Gov, 2014-present)
#   https://doh.sd.gov/health-data-reports/data-dashboards/school-immunization-data-dashboard/
#   rk = 2933043d-4de0-48b1-bc23-efcb1cc69ad7 (66 Counties + State, K & 6th Grade)
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load South Dakota FIPS lookup (State = "46", 66 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
sd_fips <- all_fips %>%
  filter(state == "SD", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

map_sd_county <- function(cnty_vec) {
  c_up <- str_remove_all(toupper(str_squish(as.character(cnty_vec))), "[^A-Z0-9 ]")
  c_up <- str_remove(c_up, "\\s+COUNTY$")
  case_when(
    c_up %in% c("SHANNON", "OGLALA LAKOTA") ~ "OGLALA LAKOTA",
    c_up %in% c("SOUTH DAKOTA", "STATE", "STATEWIDE", "ALL COUNTIES") ~ "STATE_SD",
    TRUE ~ c_up
  )
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Fetching South Dakota School Immunization Power BI data (66 Counties + State)...\n")
apim_ia <- "https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net"
rk_sch  <- "2933043d-4de0-48b1-bc23-efcb1cc69ad7"

me_resp <- httr::GET(
  paste0(apim_ia, "/public/reports/", rk_sch, "/modelsAndExploration?preferReadOnlySession=true"),
  httr_cfg, httr::user_agent(ua_str),
  httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = rk_sch),
  httr::timeout(45)
)
httr::stop_for_status(me_resp)
mid_sch <- jsonlite::fromJSON(httr::content(me_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$models[[1]]$id

grp_cols <- c("County", "School Year", "GradeYear")
sum_cols <- c(
  "TotalStudentCount", "TotalAuditedCount",
  "TotalDTapCount", "TotalUTD_IPVCount", "TotalMMRCount", "Total2VarCount",
  "TotalHepACount", "TotalHepBCount", "TotalTdapCount", "TotalMenCount",
  "TotalMedicallyExemptCount", "TotalReligiousExemptCount"
)
out_names <- c(grp_cols, sum_cols)

sel_items <- c(
  lapply(grp_cols, function(gc) list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = gc), Name = gc)),
  lapply(sum_cols, function(sc) list(
    Aggregation = list(Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = sc)), Function = 0L),
    Name = sc
  ))
)

pbi_payload <- list(
  version = "1.0.0",
  queries = list(list(
    Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
      Query = list(Version = 2L, From = list(list(Name = "t", Entity = "All Schools", Type = 0L)), Select = sel_items),
      Binding = list(
        Primary = list(Groupings = list(list(Projections = I(0:(length(sel_items) - 1L))))),
        DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 30000L))),
        Version = 1L
      ), ExecutionMetricsKind = 1L
    )))),
    QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
  )),
  cancelQueries = list(), modelId = mid_sch
)

q_resp <- httr::POST(
  paste0(apim_ia, "/public/reports/querydata?synchronous=true"),
  body = jsonlite::toJSON(pbi_payload, auto_unbox = TRUE), encode = "raw",
  httr_cfg, httr::user_agent(ua_str),
  httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                    "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = rk_sch),
  httr::timeout(60)
)
httr::stop_for_status(q_resp)
qj <- jsonlite::fromJSON(httr::content(q_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
ds <- qj$results[[1]]$result$data$dsr$DS[[1]]
vdicts <- ds$ValueDicts
dm0 <- ds$PH[[1]]$DM0
n_cols <- length(out_names)
col_dicts <- rep(NA_character_, n_cols)
for (idx_s in seq_along(dm0[[1]]$S)) {
  dn <- dm0[[1]]$S[[idx_s]]$DN
  if (!is.null(dn)) col_dicts[idx_s] <- dn
}
n_rows <- length(dm0)
mat <- vector("list", n_cols)
for (j in seq_len(n_cols)) mat[[j]] <- rep(NA_character_, n_rows)
prev <- rep(NA_character_, n_cols)
for (r_i in seq_len(n_rows)) {
  item <- dm0[[r_i]]
  c_vals <- item$C
  r_mask <- if (is.null(item$R)) 0L else as.integer(item$R)
  o_mask <- if (is.null(item[["\u00d8"]])) 0L else as.integer(item[["\u00d8"]])
  cur <- rep(NA_character_, n_cols)
  c_idx <- 1L
  for (col_i in seq_len(n_cols)) {
    bit_pos <- col_i - 1L
    if (bitwAnd(bitwShiftR(o_mask, bit_pos), 1L) == 1L) {
      val <- NA_character_
    } else if (bitwAnd(bitwShiftR(r_mask, bit_pos), 1L) == 1L) {
      val <- prev[col_i]
    } else {
      raw_v <- c_vals[[c_idx]]
      c_idx <- c_idx + 1L
      dn <- col_dicts[col_i]
      if (!is.na(dn) && !is.null(vdicts[[dn]]) && is.numeric(raw_v)) {
        val <- as.character(vdicts[[dn]][[as.integer(raw_v) + 1L]])
      } else {
        val <- ifelse(is.null(raw_v), NA_character_, as.character(raw_v))
      }
    }
    cur[col_i] <- val
    mat[[col_i]][r_i] <- val
  }
  prev <- cur
}
names(mat) <- out_names
raw_sch <- as_tibble(mat)
vroom::vroom_write(raw_sch, "raw/sd_all_schools_pbi.csv.gz", delim = ",")
cat("  Extracted SD School rows:", nrow(raw_sch), "\n")

sch_num <- raw_sch %>%
  mutate(
    cnty_lookup = map_sd_county(County),
    start_yr = suppressWarnings(as.integer(substr(`School Year`, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = case_when(
      grepl("Kindergarten", GradeYear, ignore.case = TRUE) ~ "Kindergarten",
      grepl("6", GradeYear) ~ "Grade 6",
      TRUE ~ str_squish(GradeYear)
    ),
    across(all_of(sum_cols), ~ suppressWarnings(as.numeric(.x)))
  ) %>%
  left_join(sd_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(age), nzchar(age))

agg_sd_school <- function(df_in) {
  df_in %>%
    summarise(across(all_of(sum_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    mutate(
      enrollment = ifelse(TotalAuditedCount > 0, TotalAuditedCount, TotalStudentCount),
      is_kg = (age == "Kindergarten"),
      is_g6 = (age == "Grade 6"),
      schoolvax_dtap_count      = ifelse(is_kg, TotalDTapCount, NA_real_),
      schoolvax_dtap_rate       = ifelse(is_kg & enrollment > 0, round(TotalDTapCount / enrollment * 100, 2), NA_real_),
      schoolvax_polio_count     = ifelse(is_kg, TotalUTD_IPVCount, NA_real_),
      schoolvax_polio_rate      = ifelse(is_kg & enrollment > 0, round(TotalUTD_IPVCount / enrollment * 100, 2), NA_real_),
      schoolvax_mmr_count       = ifelse(is_kg, TotalMMRCount, NA_real_),
      schoolvax_mmr_rate        = ifelse(is_kg & enrollment > 0, round(TotalMMRCount / enrollment * 100, 2), NA_real_),
      schoolvax_varicella_count = ifelse(is_kg, Total2VarCount, NA_real_),
      schoolvax_varicella_rate  = ifelse(is_kg & enrollment > 0, round(Total2VarCount / enrollment * 100, 2), NA_real_),
      schoolvax_hepa_count      = TotalHepACount,
      schoolvax_hepa_rate       = ifelse(enrollment > 0 & TotalHepACount > 0, round(TotalHepACount / enrollment * 100, 2), NA_real_),
      schoolvax_hepb_count      = TotalHepBCount,
      schoolvax_hepb_rate       = ifelse(enrollment > 0 & TotalHepBCount > 0, round(TotalHepBCount / enrollment * 100, 2), NA_real_),
      schoolvax_tdap_count      = ifelse(is_g6, TotalTdapCount, NA_real_),
      schoolvax_tdap_rate       = ifelse(is_g6 & enrollment > 0, round(TotalTdapCount / enrollment * 100, 2), NA_real_),
      schoolvax_meningococcal_count = ifelse(is_g6, TotalMenCount, NA_real_),
      schoolvax_meningococcal_rate  = ifelse(is_g6 & enrollment > 0, round(TotalMenCount / enrollment * 100, 2), NA_real_),
      schoolvax_total_exempt_med_count = TotalMedicallyExemptCount,
      schoolvax_total_exempt_med_rate  = ifelse(enrollment > 0, round(TotalMedicallyExemptCount / enrollment * 100, 2), NA_real_),
      schoolvax_total_exempt_rel_count = TotalReligiousExemptCount,
      schoolvax_total_exempt_rel_rate  = ifelse(enrollment > 0, round(TotalReligiousExemptCount / enrollment * 100, 2), NA_real_),
      schoolvax_total_exempt_rate      = ifelse(enrollment > 0, round((TotalMedicallyExemptCount + TotalReligiousExemptCount) / enrollment * 100, 2), NA_real_)
    ) %>%
    select(geography, time, age, enrollment, starts_with("schoolvax_"))
}

sch_co <- sch_num %>% group_by(geography, time, age) %>% agg_sd_school()
sch_st <- sch_num %>% mutate(geography = "46") %>% group_by(geography, time, age) %>% agg_sd_school()

data_school <- bind_rows(sch_co, sch_st) %>%
  filter(enrollment > 0) %>%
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
cat("South Dakota SD DOH School Immunization Audit ingestion complete!\n")
