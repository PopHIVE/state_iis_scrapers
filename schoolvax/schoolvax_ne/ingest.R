# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ne -> schoolvax/schoolvax_ne)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Mandatory annual public and private school compliance and exemption survey (SIS_Snowflake) under Neb. Rev. Stat. 79-217..223, distinct from NESIIS registry data.
# =============================================================================
# Nebraska School Immunization Survey (DHHS SIS) Ingestion
# Source: Nebraska DHHS Public Data Dashboards — School Immunization Survey
#   https://dhhs.ne.gov/Pages/Public-Data-Dashboards.aspx
#   Power BI US Gov APIM: https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net
#   rk = 509f2c2e-e13f-4867-a6bb-007e47c1a9cd (All 93 Counties + State, 2018-2026)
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

# Load Nebraska FIPS lookup (State = "31", 93 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ne_fips <- all_fips %>%
  filter(state == "NE", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

apim_base <- "https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net"
rk_ne <- "509f2c2e-e13f-4867-a6bb-007e47c1a9cd"
ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Server-side aggregated Power BI query (Function = 4L -> Max per unique cell)
query_ne_snowflake <- function() {
  me_resp <- httr::GET(
    paste0(apim_base, "/public/reports/", rk_ne, "/modelsAndExploration?preferReadOnlySession=true"),
    httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us",
                      "Referer" = "https://app.powerbigov.us/", "X-PowerBI-ResourceKey" = rk_ne),
    httr::timeout(45)
  )
  httr::stop_for_status(me_resp)
  model_id <- jsonlite::fromJSON(httr::content(me_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$models[[1]]$id

  grp_cols <- c("SCHOOL_YEAR", "RECORD_TYPE", "COHORT", "VACCINE", "GEO_LEVEL", "GEO_NAME")
  agg_cols <- c("TOTAL_EVALUATED_COUNT", "VACCINATED_COUNT", "COVERAGE_RATE_PCT",
                "MEDICAL_EXEMPTION_RATE_PCT", "RELIGIOUS_EXEMPTION_RATE_PCT")
  out_names <- c(grp_cols, agg_cols)

  select_items <- c(
    lapply(grp_cols, function(gc) list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = gc), Name = gc)),
    lapply(agg_cols, function(ac) list(
      Aggregation = list(Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = ac)), Function = 4L),
      Name = ac
    ))
  )

  payload <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(
        SemanticQueryDataShapeCommand = list(
          Query = list(Version = 2L, From = list(list(Name = "t", Entity = "SIS_Snowflake", Type = 0L)), Select = select_items),
          Binding = list(
            Primary = list(Groupings = list(list(Projections = I(0:(length(select_items) - 1L))))),
            DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 30000L))),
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
    paste0(apim_base, "/public/reports/querydata?synchronous=true"),
    body = jsonlite::toJSON(payload, auto_unbox = TRUE), encode = "raw",
    httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                      "Origin" = "https://app.powerbigov.us", "Referer" = "https://app.powerbigov.us/",
                      "X-PowerBI-ResourceKey" = rk_ne),
    httr::timeout(60)
  )
  httr::stop_for_status(q_resp)
  q_json <- jsonlite::fromJSON(httr::content(q_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)

  ds <- q_json$results[[1]]$result$data$dsr$DS[[1]]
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
  as_tibble(mat)
}

cat("Fetching Nebraska SIS_Snowflake table (93 Counties + State, 2018-present)...\n")
raw_ne <- query_ne_snowflake()
vroom::vroom_write(raw_ne, "raw/ne_sis_snowflake.csv.gz", delim = ",")
cat("  Extracted NE rows:", nrow(raw_ne), "\n")

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

ne_filtered <- raw_ne %>%
  filter(GEO_LEVEL %in% c("County", "State")) %>%
  mutate(
    county_clean = GEO_NAME %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish(),
    start_yr = suppressWarnings(as.integer(substr(SCHOOL_YEAR, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = str_squish(COHORT),
    enrollment = suppressWarnings(as.numeric(TOTAL_EVALUATED_COUNT)),
    vax_cnt    = suppressWarnings(as.numeric(VACCINATED_COUNT)),
    cov_rate   = scale_pct(COVERAGE_RATE_PCT),
    med_rate   = scale_pct(MEDICAL_EXEMPTION_RATE_PCT),
    rel_rate   = scale_pct(RELIGIOUS_EXEMPTION_RATE_PCT),
    slug = case_when(
      VACCINE == "All Vaccines" ~ "all_req",
      VACCINE == "DTaP"         ~ "dtap",
      VACCINE == "Tdap"         ~ "tdap",
      VACCINE == "Polio"        ~ "polio",
      VACCINE == "MMR"          ~ "mmr",
      VACCINE == "Hepatitis B"  ~ "hepb",
      VACCINE == "Varicella"    ~ "varicella",
      TRUE ~ NA_character_
    )
  ) %>%
  left_join(ne_fips, by = "county_clean") %>%
  mutate(geography = ifelse(GEO_LEVEL == "State" | county_clean %in% c("NEBRASKA", "STATE"), "31", geography)) %>%
  filter(!is.na(geography), !is.na(start_yr))

meta_ne <- ne_filtered %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = max(enrollment, na.rm = TRUE),
    schoolvax_total_exempt_med_rate = first(na.omit(med_rate[RECORD_TYPE == "Cohort Exemption" | VACCINE == "All Vaccines"])),
    schoolvax_total_exempt_rel_rate = first(na.omit(rel_rate[RECORD_TYPE == "Cohort Exemption" | VACCINE == "All Vaccines"])),
    .groups = "drop"
  ) %>%
  mutate(enrollment = ifelse(is.infinite(enrollment), NA_real_, enrollment))

vax_long <- bind_rows(
  ne_filtered %>% filter(!is.na(slug), !is.na(cov_rate)) %>%
    transmute(geography, time, age, col = paste0("schoolvax_", slug, "_rate"), val = cov_rate),
  ne_filtered %>% filter(!is.na(slug), !is.na(vax_cnt)) %>%
    transmute(geography, time, age, col = paste0("schoolvax_", slug, "_count"), val = vax_cnt)
)

data_ne <- vax_long %>%
  group_by(geography, time, age, col) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  left_join(meta_ne, by = c("geography", "time", "age")) %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_ne, "standard/data.csv.gz", delim = ",")
cat("Saved NE standard/data.csv.gz:", nrow(data_ne), "rows x", ncol(data_ne), "cols\n")

raw_state <- list(
  rows = nrow(raw_ne),
  hash = digest::digest(raw_ne)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Nebraska ingestion complete!\n")
