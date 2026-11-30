# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_ri -> schoolvax/schoolvax_ri)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Rhode Island Department of Health (RIDOH) School Immunization Survey and Childcare Provider Immunization Survey aggregated by town/county and state, distinct from population-level RICAIR registry surveillance.
# =============================================================================
# Rhode Island RIDOH Annual School Immunization Survey & Childcare Provider Survey Ingestion
# Source: Rhode Island Department of Health (RIDOH) Immunization Data Hub
#   https://ricair-data-rihealth.hub.arcgis.com/pages/home
#   Power BI US Gov Cloud APIM: https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net
#   1. RIDOH Childcare Provider Survey (19-59mo by Town -> County + State): 9fc04d87-5816-4699-907b-42824819a8b5
#   2. RIDOH Annual School Immunization Survey (State & Town -> County):    12756532-c45d-41a6-b25c-5baac722958c & b1dad79c-9c0d-46db-a205-7dcb6ab9de6e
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

# Deterministic mapping of all 39 Rhode Island municipalities to RI's 5 counties
ri_town_fips <- c(
  # Bristol County (44001)
  "BARRINGTON"       = "44001", "BRISTOL"          = "44001", "WARREN"           = "44001",
  # Kent County (44003)
  "COVENTRY"         = "44003", "EAST GREENWICH"   = "44003", "WARWICK"          = "44003",
  "WEST GREENWICH"   = "44003", "WEST WARWICK"     = "44003",
  # Newport County (44005)
  "JAMESTOWN"        = "44005", "LITTLE COMPTON"   = "44005", "MIDDLETOWN"       = "44005",
  "NEWPORT"          = "44005", "PORTSMOUTH"       = "44005", "TIVERTON"         = "44005",
  # Providence County (44007)
  "BURRILLVILLE"     = "44007", "CENTRAL FALLS"    = "44007", "CRANSTON"         = "44007",
  "CUMBERLAND"       = "44007", "EAST PROVIDENCE"  = "44007", "FOSTER"           = "44007",
  "GLOCESTER"        = "44007", "JOHNSTON"         = "44007", "LINCOLN"          = "44007",
  "NORTH PROVIDENCE" = "44007", "NORTH SMITHFIELD" = "44007", "PAWTUCKET"        = "44007",
  "PROVIDENCE"       = "44007", "SCITUATE"         = "44007", "SMITHFIELD"       = "44007",
  "WOONSOCKET"       = "44007",
  # Washington County (44009)
  "CHARLESTOWN"      = "44009", "EXETER"           = "44009", "HOPKINTON"        = "44009",
  "NARRAGANSETT"     = "44009", "NEW SHOREHAM"     = "44009", "BLOCK ISLAND"     = "44009",
  "NORTH KINGSTOWN"  = "44009", "RICHMOND"         = "44009", "SOUTH KINGSTOWN"  = "44009",
  "WESTERLY"         = "44009"
)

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
  v <- suppressWarnings(as.numeric(gsub("%", "", x)))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

# =============================================================================
# PART 1: RIDOH Childcare Provider Survey (19-59 Months, 39 Towns -> 5 Counties + State)
# =============================================================================
cat("Fetching Rhode Island RIDOH Childcare Provider Survey (19-59mo) town table...\n")
raw_cc <- query_pbi_table(
  apim_base,
  "9fc04d87-5816-4699-907b-42824819a8b5",
  "childcare_town",
  c("Season", "Town", "Number of children 19-59 months old", "Children with all required vaccines",
    "Children missing MMR", "Children missing DTaP", "Children missing varicella",
    "Children missing pneumococcal", "Children without flu vaccine")
)
vroom::vroom_write(raw_cc, "raw/ri_childcare_town.csv.gz", delim = ",")

cc_parsed <- raw_cc %>%
  mutate(
    town_up = toupper(str_squish(str_remove(Town, "(?i)\\s*(town|city)$"))),
    geography = unname(ri_town_fips[town_up]),
    start_yr = suppressWarnings(as.integer(substr(Season, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    pop   = suppressWarnings(as.numeric(`Number of children 19-59 months old`)),
    all_c = suppressWarnings(as.numeric(`Children with all required vaccines`)),
    mmr_c = pop - suppressWarnings(as.numeric(`Children missing MMR`)),
    dtp_c = pop - suppressWarnings(as.numeric(`Children missing DTaP`)),
    var_c = pop - suppressWarnings(as.numeric(`Children missing varicella`)),
    pcv_c = pop - suppressWarnings(as.numeric(`Children missing pneumococcal`)),
    flu_c = pop - suppressWarnings(as.numeric(`Children without flu vaccine`))
  ) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(pop), pop > 0)

agg_cc <- function(df) {
  df %>%
    summarise(
      enrollment              = sum(pop, na.rm = TRUE),
      schoolvax_all_req_count = sum(all_c, na.rm = TRUE),
      schoolvax_mmr_count     = sum(mmr_c, na.rm = TRUE),
      schoolvax_dtap_count    = sum(dtp_c, na.rm = TRUE),
      schoolvax_varicella_count = sum(var_c, na.rm = TRUE),
      schoolvax_pcv_count     = sum(pcv_c, na.rm = TRUE),
      schoolvax_flu_count     = sum(flu_c, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      schoolvax_all_req_rate   = round(schoolvax_all_req_count / enrollment * 100, 2),
      schoolvax_mmr_rate       = round(schoolvax_mmr_count / enrollment * 100, 2),
      schoolvax_dtap_rate      = round(schoolvax_dtap_count / enrollment * 100, 2),
      schoolvax_varicella_rate = round(schoolvax_varicella_count / enrollment * 100, 2),
      schoolvax_pcv_rate       = round(schoolvax_pcv_count / enrollment * 100, 2),
      schoolvax_flu_rate       = round(schoolvax_flu_count / enrollment * 100, 2)
    )
}

cc_county <- cc_parsed %>% group_by(geography, time) %>% agg_cc()
cc_state  <- cc_parsed %>% group_by(time) %>% agg_cc() %>% mutate(geography = "44")
data_cc   <- bind_rows(cc_county, cc_state) %>%
  mutate(age = "19-59 Months (Child Care)") %>%
  relocate(geography, time, age, enrollment)

# =============================================================================
# PART 2: RIDOH Annual School Immunization Survey (Statewide + County Rollup)
# =============================================================================
cat("Fetching Rhode Island RIDOH Annual School Immunization Survey tables...\n")
raw_sch_st <- query_pbi_table(
  apim_base, "12756532-c45d-41a6-b25c-5baac722958c", "School table",
  c("school_year", "grade", "vaccine", "percent")
)
raw_sch_tw <- query_pbi_table(
  apim_base, "b1dad79c-9c0d-46db-a205-7dcb6ab9de6e", "school_towns",
  c("Year", "City_town", "Grade", "School_type", "measure", "value", "N_schools")
)
vroom::vroom_write(raw_sch_st, "raw/ri_school_state.csv.gz", delim = ",")
vroom::vroom_write(raw_sch_tw, "raw/ri_school_towns.csv.gz", delim = ",")

sch_vax_map <- function(v) {
  vl <- tolower(str_squish(v))
  case_when(
    grepl("all required|meeting immunization", vl) ~ "schoolvax_all_req_rate",
    grepl("dtap", vl)                              ~ "schoolvax_dtap_rate",
    grepl("tdap", vl)                              ~ "schoolvax_tdap_rate",
    grepl("polio", vl)                             ~ "schoolvax_polio_rate",
    grepl("mmr", vl)                               ~ "schoolvax_mmr_rate",
    grepl("hepatitis b|hepb", vl)                  ~ "schoolvax_hepb_rate",
    grepl("varicella", vl)                         ~ "schoolvax_varicella_rate",
    grepl("meningococcal", vl)                     ~ "schoolvax_meningococcal_rate",
    grepl("hpv", vl)                               ~ "schoolvax_hpv_rate",
    grepl("religious", vl)                         ~ "schoolvax_total_exempt_rel_rate",
    grepl("medical", vl)                           ~ "schoolvax_total_exempt_med_rate",
    TRUE                                           ~ NA_character_
  )
}

sch_st_wide <- raw_sch_st %>%
  mutate(
    geography = "44",
    start_yr = suppressWarnings(as.integer(substr(school_year, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = paste0("Grade ", toupper(str_squish(grade))),
    age = ifelse(age %in% c("Grade K", "Grade KINDERGARTEN"), "Kindergarten", age),
    col = sch_vax_map(vaccine),
    val = scale_pct(percent)
  ) %>%
  filter(!is.na(start_yr), !is.na(col), !is.na(val)) %>%
  group_by(geography, time, age, col) %>%
  summarise(val = first(na.omit(val)), .groups = "drop")

sch_co_wide <- raw_sch_tw %>%
  filter(is.na(School_type) | toupper(str_squish(School_type)) %in% c("ALL", "TOTAL", "ALL SCHOOLS")) %>%
  mutate(
    town_up = toupper(str_squish(str_remove(City_town, "(?i)\\s*(town|city)$"))),
    geography = unname(ri_town_fips[town_up]),
    start_yr = suppressWarnings(as.integer(substr(Year, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = paste0("Grade ", toupper(str_squish(Grade))),
    age = ifelse(age %in% c("Grade K", "Grade KINDERGARTEN"), "Kindergarten", age),
    col = sch_vax_map(measure),
    val = scale_pct(value),
    wt  = pmax(suppressWarnings(as.numeric(N_schools)), 1, na.rm = TRUE)
  ) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(col), !is.na(val)) %>%
  group_by(geography, time, age, col) %>%
  summarise(val = round(weighted.mean(val, wt, na.rm = TRUE), 2), .groups = "drop")

data_school <- bind_rows(
  bind_rows(sch_st_wide, sch_co_wide) %>%
    group_by(geography, time, age, col) %>%
    summarise(val = first(na.omit(val)), .groups = "drop") %>%
    pivot_wider(names_from = col, values_from = val),
  data_cc
) %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(data_school),
  hash = digest::digest(list(raw_cc, raw_sch_st, raw_sch_tw))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Rhode Island RIDOH School & Childcare Survey ingestion complete!\n")
