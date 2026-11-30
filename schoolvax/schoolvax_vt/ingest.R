# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_vt -> schoolvax/schoolvax_vt)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Vermont Department of Health (VDH) School, Child Care, and College Vaccination Survey aggregated by county and state, distinct from population-level VT IMR registry surveillance.
# =============================================================================
# Vermont DOH Annual School, Child Care, & College Vaccination Survey Ingestion
# Source: VT DOH School, Child Care & College Vaccination Power BI US Gov Dashboard
#   https://www.healthvermont.gov/stats/surveillance-reporting-topic/school-vaccination-data
#   rk = 98a96903-3401-4d74-bf85-107a1dfab98c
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

# Load Vermont FIPS lookup (State = "50", 14 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
vt_fips <- all_fips %>%
  filter(state == "VT", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

apim_base <- "https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net"
ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

query_pbi_table <- function(apim_url, resource_key, table_name, columns, top_n = 30000L) {
  me_resp <- httr::GET(
    paste0(apim_url, "/public/reports/", resource_key, "/modelsAndExploration?preferReadOnlySession=true"),
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(
      "Accept" = "application/json",
      "Origin" = "https://app.powerbigov.us",
      "Referer" = "https://app.powerbigov.us/",
      "X-PowerBI-ResourceKey" = resource_key
    ),
    httr::timeout(45)
  )
  httr::stop_for_status(me_resp)
  me_json <- jsonlite::fromJSON(httr::content(me_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  model_id <- me_json$models[[1]]$id

  select_items <- lapply(columns, function(col) {
    list(
      Column = list(Expression = list(SourceRef = list(Source = "t")), Property = col),
      Name = paste0(table_name, ".", col)
    )
  })

  payload <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(
        SemanticQueryDataShapeCommand = list(
          Query = list(
            Version = 2L,
            From = list(list(Name = "t", Entity = table_name, Type = 0L)),
            Select = select_items
          ),
          Binding = list(
            Primary = list(Groupings = list(list(Projections = I(0:(length(columns) - 1L))))),
            DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = as.integer(top_n)))),
            Version = 1L
          ),
          ExecutionMetricsKind = 1L
        )
      ))),
      QueryId = "",
      ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(),
    modelId = model_id
  )

  q_resp <- httr::POST(
    paste0(apim_url, "/public/reports/querydata?synchronous=true"),
    body = jsonlite::toJSON(payload, auto_unbox = TRUE),
    encode = "raw",
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(
      "Accept" = "application/json",
      "Content-Type" = "application/json;charset=UTF-8",
      "Origin" = "https://app.powerbigov.us",
      "Referer" = "https://app.powerbigov.us/",
      "X-PowerBI-ResourceKey" = resource_key
    ),
    httr::timeout(60)
  )
  httr::stop_for_status(q_resp)
  q_json <- jsonlite::fromJSON(httr::content(q_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)

  ds <- q_json$results[[1]]$result$data$dsr$DS[[1]]
  vdicts <- ds$ValueDicts
  dm0 <- ds$PH[[1]]$DM0
  if (is.null(dm0) || length(dm0) == 0) return(tibble())

  n_cols <- length(columns)
  col_dicts <- rep(NA_character_, n_cols)
  if (!is.null(dm0[[1]]$S)) {
    for (idx_s in seq_along(dm0[[1]]$S)) {
      dn <- dm0[[1]]$S[[idx_s]]$DN
      if (!is.null(dn)) col_dicts[idx_s] <- dn
    }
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
  names(mat) <- columns
  as_tibble(mat)
}

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

cat("Fetching Vermont School & Child Care county/state vaccination table...\n")
raw_sch <- query_pbi_table(
  apim_base,
  "98a96903-3401-4d74-bf85-107a1dfab98c",
  "countystate_all_long",
  c("School Year", "typeofschool", "unitofanalysis", "Public or Independent",
    "Grades", "Enrollment", "Percentage", "Exemption", "Immunization", "Geography", "Percent")
)
vroom::vroom_write(raw_sch, "raw/vt_school_childcare.csv.gz", delim = ",")

sch_cleaned <- raw_sch %>%
  filter(
    unitofanalysis %in% c("County", "Statewide"),
    `Public or Independent` == "All"
  ) %>%
  mutate(
    geo_up = toupper(str_squish(str_remove(Geography, "\\s+COUNTY$"))),
    start_yr = suppressWarnings(as.integer(substr(`School Year`, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = case_when(
      typeofschool == "Child care" ~ "Child Care",
      typeofschool == "K-12" & Grades == "Kindergarten only" ~ "Kindergarten",
      typeofschool == "K-12" ~ "K-12",
      TRUE ~ str_squish(typeofschool)
    ),
    enrollment = suppressWarnings(as.numeric(Enrollment)),
    is_supp = grepl("\\*", as.character(Percent)),
    val = scale_pct(Percentage),
    measure = case_when(
      Immunization == "Fully Immunized"        ~ "schoolvax_all_req_rate",
      Immunization %in% c("DTaP/Tdap", "DTaP") ~ "schoolvax_dtap_rate",
      Immunization == "Polio"                  ~ "schoolvax_polio_rate",
      Immunization == "MMR"                    ~ "schoolvax_mmr_rate",
      Immunization == "HepB"                   ~ "schoolvax_hepb_rate",
      Immunization == "Varicella"              ~ "schoolvax_varicella_rate",
      Immunization == "Hib"                    ~ "schoolvax_hib_rate",
      Immunization == "PCV"                    ~ "schoolvax_pcv_rate",
      Immunization == "Meningococcal"          ~ "schoolvax_meningococcal_rate",
      Exemption == "Medical Exemptions"        ~ "schoolvax_total_exempt_med_rate",
      Exemption == "Religious Exemptions"      ~ "schoolvax_total_exempt_rel_rate",
      Exemption == "Provisional Admittance"    ~ "schoolvax_provisional_rate",
      TRUE ~ NA_character_
    )
  ) %>%
  left_join(vt_fips, by = c("geo_up" = "county_clean")) %>%
  mutate(
    geography = ifelse(geo_up %in% c("VERMONT", "STATEWIDE", "STATE"), "50", geography)
  ) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(measure))

meta_sch <- sch_cleaned %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = max(enrollment, na.rm = TRUE),
    suppressed_flag = any(is_supp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(enrollment = ifelse(is.infinite(enrollment), NA_real_, enrollment))

data_sch <- sch_cleaned %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  left_join(meta_sch, by = c("geography", "time", "age")) %>%
  relocate(geography, time, age, enrollment, suppressed_flag) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_sch, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_sch), "rows x", ncol(data_sch), "cols\n")

raw_state <- list(
  rows = nrow(data_sch),
  hash = digest::digest(raw_sch)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Vermont DOH School & Child Care Survey ingestion complete!\n")
