# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_nd -> schoolvax/schoolvax_nd)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual North Dakota School Immunization Survey across Kindergarten, Grade 7, and Grade 11 (2008-present), distinct from population-level NDIIS registry cohort surveillance.
# =============================================================================
# North Dakota HHS Annual School Immunization Survey Ingestion
# Source: ND HHS School Immunization Coverage Dashboard (Power BI US Gov)
#   https://www.hhs.nd.gov/immunizations/coverage-rates
#   APIM: https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net
#   rk = d9248c9f-d4b0-4b82-8792-3a72167368b7 (Kindergarten, Grade 7, Grade 11)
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

# Load North Dakota FIPS lookup (State = "38", 53 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nd_fips <- all_fips %>%
  filter(state == "ND", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

apim_base <- "https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net"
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
      Column = list(
        Expression = list(SourceRef = list(Source = "t")),
        Property = col
      ),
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

cat("Fetching ND HHS School Immunization Survey county table (2008-present)...\n")
raw_sch <- query_pbi_table(
  apim_base,
  "d9248c9f-d4b0-4b82-8792-3a72167368b7",
  "County",
  c("School Year", "County", "Grade", "DTaP Rate", "MMR Rate", "Polio Rate",
    "HepB Rate", "Chickenpox Rate", "Tdap Rate", "Meningococcal Rate",
    "Medical Exempt Rate", "Religious Exempt Rate", "PB Exempt")
)
vroom::vroom_write(raw_sch, "raw/nd_school_county.csv.gz", delim = ",")

data_school <- raw_sch %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
    start_yr = suppressWarnings(as.integer(substr(`School Year`, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = case_when(
      tolower(str_squish(Grade)) == "k"  ~ "Kindergarten",
      str_squish(Grade) == "7"           ~ "Grade 7",
      str_squish(Grade) == "11"          ~ "Grade 11",
      TRUE ~ str_squish(Grade)
    ),
    schoolvax_dtap_rate             = scale_pct(`DTaP Rate`),
    schoolvax_mmr_rate              = scale_pct(`MMR Rate`),
    schoolvax_polio_rate            = scale_pct(`Polio Rate`),
    schoolvax_hepb_rate             = scale_pct(`HepB Rate`),
    schoolvax_varicella_rate        = scale_pct(`Chickenpox Rate`),
    schoolvax_tdap_rate             = scale_pct(`Tdap Rate`),
    schoolvax_meningococcal_rate    = scale_pct(`Meningococcal Rate`),
    schoolvax_total_exempt_med_rate = scale_pct(`Medical Exempt Rate`),
    schoolvax_total_exempt_rel_rate = scale_pct(`Religious Exempt Rate`),
    schoolvax_total_exempt_per_rate = scale_pct(`PB Exempt`)
  ) %>%
  left_join(nd_fips, by = "county_clean") %>%
  mutate(
    geography = ifelse(county_clean %in% c("NORTH DAKOTA", "STATE", "STATEWIDE"), "38", geography)
  ) %>%
  filter(!is.na(geography), !is.na(start_yr)) %>%
  select(
    geography, time, age,
    schoolvax_dtap_rate, schoolvax_mmr_rate, schoolvax_polio_rate, schoolvax_hepb_rate, schoolvax_varicella_rate,
    schoolvax_tdap_rate, schoolvax_meningococcal_rate,
    schoolvax_total_exempt_med_rate, schoolvax_total_exempt_rel_rate, schoolvax_total_exempt_per_rate
  ) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time, age)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(raw_sch),
  hash = digest::digest(raw_sch)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("North Dakota School Immunization Survey ingestion complete!\n")
