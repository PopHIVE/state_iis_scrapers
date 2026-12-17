# =============================================================================
# North Dakota Immunization Information System (NDIIS) Data Ingestion
# Source: North Dakota Health and Human Services (HHS) Immunization Coverage Dashboards
#   https://www.hhs.nd.gov/immunizations/coverage-rates
#   Power BI US Gov Cloud APIM: https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net
#   1. Infant / Childhood (19-35mo):  2f06d0bb-78f0-458f-a4f4-db02f6141fc7
#   2. Adolescent (13-17yr):          8bac0267-c380-46bd-84f4-5d4118373312
#   3. Adult (19+ / 50+ / 60+ / 65+): 9a9c393c-ba58-4f88-a7e7-29b9e9d1442e
#   4. Respiratory (Flu, COVID):      295603bd-4c10-4ed2-9faa-c96fbe05428d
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

# Power BI US Gov querydata helper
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

parse_nd_quarter <- function(q_vec) {
  yr <- str_extract(q_vec, "20[0-9]{2}")
  rem <- str_remove(q_vec, "20[0-9]{2}")
  qn <- str_extract(rem, "[1-4]")
  mmdd <- case_when(
    qn == "1" ~ "03-31",
    qn == "2" ~ "06-30",
    qn == "3" ~ "09-30",
    qn == "4" ~ "12-31",
    TRUE ~ NA_character_
  )
  ifelse(!is.na(yr) & !is.na(mmdd), paste0(yr, "-", mmdd), NA_character_)
}

scale_proportion_to_pct <- function(x) {
  round(suppressWarnings(as.numeric(x)) * 100, 2)
}

parse_pct <- function(x) {
  round(suppressWarnings(as.numeric(x)), 2)
}

# =============================================================================
# PART 1: Routine Childhood (19-35mo), Adolescent (13-17yr), & Adult NDIIS Rates
# =============================================================================
cat("Fetching NDIIS Infant, Adolescent, and Adult county immunization tables...\n")
raw_inf <- query_pbi_table(apim_base, "2f06d0bb-78f0-458f-a4f4-db02f6141fc7", "INFANT_COUNTY",
                           c("County", "FIPS_County", "Quarter", "Rate_Type", "Rate"))
raw_adol <- query_pbi_table(apim_base, "8bac0267-c380-46bd-84f4-5d4118373312", "reporting_adolescent_county",
                            c("County", "FIPS_County", "Quarter", "Rate_Type", "Rate", "Rate_Pct"))
raw_adult <- query_pbi_table(apim_base, "9a9c393c-ba58-4f88-a7e7-29b9e9d1442e", "reporting_adult_county",
                             c("County", "FIPS_County", "Quarter", "Rate_Type", "Rate", "Rate_Pct"))

vroom::vroom_write(raw_inf, "raw/nd_infant_county.csv.gz", delim = ",")
vroom::vroom_write(raw_adol, "raw/nd_adolescent_county.csv.gz", delim = ",")
vroom::vroom_write(raw_adult, "raw/nd_adult_county.csv.gz", delim = ",")

routine_map <- c(
  "4:3:1:3:3:1:4 Series"              = "iis_7series_rate",
  "DTaP"                              = "iis_dtap_rate",
  "Polio"                             = "iis_polio_rate",
  "MMR"                               = "iis_mmr_rate",
  "Hib UTD"                           = "iis_hib_rate",
  "Hepatitis B"                       = "iis_hepb_rate",
  "Hepatitis A"                       = "iis_hepa_rate",
  "Varicella"                         = "iis_varicella_rate",
  "PCV"                               = "iis_pcv_rate",
  "Rotavirus UTD"                     = "iis_rotavirus_rate",
  "Td/Tdap"                           = "iis_tdap_rate",
  "Td/Tdap within the last 10 years"  = "iis_tdap_rate",
  "MCV4 dose 1"                       = "iis_meningococcal_rate",
  "MCV4 dose 2"                       = "iis_meningococcal_2dose_rate",
  "Men B dose 1"                      = "iis_menb_1dose_rate",
  "Men B UTD"                         = "iis_menb_rate",
  "HPV series start"                  = "iis_hpv_1dose_rate",
  "HPV series complete"               = "iis_hpv_rate",
  "Hepatitis B UTD age 19 to 59 years"= "iis_hepb_rate",
  "Pneumococcal UTD 50-64 years"      = "iis_pneumococcal_50_64_rate",
  "Pneumococcal UTD after 65 years"   = "iis_pneumococcal_rate",
  "Shingrix\u00ae dose 1 after 50 years" = "iis_zoster_1dose_rate",
  "Shingrix\u00ae UTD after 50 years"    = "iis_zoster_rate",
  "RSV vaccine age 60 to 74 years"    = "iis_rsv_60_74_rate",
  "RSV vaccine after 75 years"        = "iis_rsv_75plus_rate"
)

clean_nd_routine <- function(df, age_label) {
  has_pct <- "Rate_Pct" %in% names(df)
  df %>%
    mutate(
      county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
      time = parse_nd_quarter(Quarter),
      age = age_label,
      rt_clean = str_squish(Rate_Type),
      measure = case_when(
        rt_clean %in% names(routine_map) ~ unname(routine_map[rt_clean]),
        grepl("Shingrix.*dose 1", rt_clean, ignore.case = TRUE) ~ "iis_zoster_1dose_rate",
        grepl("Shingrix.*UTD", rt_clean, ignore.case = TRUE)    ~ "iis_zoster_rate",
        TRUE ~ NA_character_
      ),
      val = if (has_pct) {
        dplyr::coalesce(parse_pct(Rate_Pct), scale_proportion_to_pct(Rate))
      } else {
        scale_proportion_to_pct(Rate)
      }
    ) %>%
    left_join(nd_fips, by = "county_clean") %>%
    mutate(
      geography = ifelse(county_clean %in% c("NORTH DAKOTA", "STATE", "STATEWIDE"), "38", geography)
    ) %>%
    filter(!is.na(geography), !is.na(time), !is.na(measure), !is.na(val)) %>%
    select(geography, time, age, measure, val)
}

routine_all <- bind_rows(
  clean_nd_routine(raw_inf, "19-35 Months"),
  clean_nd_routine(raw_adol, "13-17 Years"),
  clean_nd_routine(raw_adult, "Adults")
)

data_routine <- routine_all %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: Respiratory Immunization (Influenza & COVID-19 by County & AgeGroup)
# =============================================================================
cat("Fetching NDIIS Respiratory (Influenza & COVID-19) county tables...\n")
raw_flu <- query_pbi_table(apim_base, "295603bd-4c10-4ed2-9faa-c96fbe05428d",
                           "reporting_respiratory_influenza_county",
                           c("SeasonLabel", "County", "AgeGroup", "Numerator", "Denominator", "Rate"))
raw_cov <- query_pbi_table(apim_base, "295603bd-4c10-4ed2-9faa-c96fbe05428d",
                           "reporting_respiratory_covid_county",
                           c("SeasonLabel", "County", "AgeGroup", "Numerator", "Denominator", "Rate"))

vroom::vroom_write(raw_flu, "raw/nd_resp_flu_county.csv.gz", delim = ",")
vroom::vroom_write(raw_cov, "raw/nd_resp_covid_county.csv.gz", delim = ",")

clean_nd_resp <- function(df, vax_prefix) {
  co_df <- df %>%
    mutate(
      county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
      season = str_squish(str_remove(SeasonLabel, "(?i)\\s*season$")),
      end_yr = suppressWarnings(as.integer(str_match(season, "-(20[0-9]{2})")[, 2])),
      time = ifelse(!is.na(end_yr), sprintf("%04d-05-31", end_yr), NA_character_),
      age = str_squish(AgeGroup),
      num = suppressWarnings(as.numeric(Numerator)),
      den = suppressWarnings(as.numeric(Denominator)),
      rate = scale_proportion_to_pct(Rate)
    ) %>%
    left_join(nd_fips, by = "county_clean") %>%
    mutate(geography = ifelse(county_clean %in% c("NORTH DAKOTA", "STATE", "STATEWIDE"), "38", geography)) %>%
    filter(!is.na(geography), !is.na(time), !is.na(age))

  st_df <- co_df %>%
    filter(nchar(geography) == 5) %>%
    group_by(time, season, age) %>%
    summarise(
      num = sum(num, na.rm = TRUE),
      den = sum(den, na.rm = TRUE),
      rate = ifelse(sum(den, na.rm = TRUE) > 0, round(sum(num, na.rm = TRUE) / sum(den, na.rm = TRUE) * 100, 2), NA_real_),
      .groups = "drop"
    ) %>%
    mutate(geography = "38")

  bind_rows(
    co_df %>% select(geography, time, season, age, num, den, rate),
    st_df
  ) %>%
    group_by(geography, time, season, age) %>%
    summarise(
      num = first(na.omit(num)),
      den = first(na.omit(den)),
      rate = first(na.omit(rate)),
      .groups = "drop"
    ) %>%
    rename(
      !!paste0("iis_", vax_prefix, "_count") := num,
      !!paste0("iis_", vax_prefix, "_pop")   := den,
      !!paste0("iis_", vax_prefix, "_rate")  := rate
    )
}

data_respiratory <- clean_nd_resp(raw_flu, "flu") %>%
  full_join(clean_nd_resp(raw_cov, "covid"), by = c("geography", "time", "season", "age")) %>%
  arrange(geography, time, season, age)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  resp_rows = nrow(data_respiratory),
  hash = digest::digest(list(raw_inf, raw_adol, raw_adult, raw_flu, raw_cov))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("North Dakota NDIIS ingestion complete!\n")
