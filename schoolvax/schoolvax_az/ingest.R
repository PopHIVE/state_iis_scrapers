# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_az -> schoolvax/schoolvax_az)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Arizona Department of Health Services (AZDHS) Immunization Data Reports (IDR) of enrolled Child Care, Kindergarten, and 6th Grade students reported by schools/childcare facilities across Arizona's 15 counties, distinct from population-level ASIIS registry data.
# =============================================================================
# Arizona AZDHS Immunization Data Report (IDR) School & Childcare Ingestion
# Source: AZDHS Immunization Data Report (IDR) School & Childcare Dashboard (Power BI US Gov)
#   https://www.azdhs.gov/preparedness/epidemiology-disease-control/immunization/index.php#reports-immunization-coverage
#   Power BI US Gov APIM: https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net
#   rk = 1a392948-7793-4094-a531-063175c2315d (Childcare, Kindergarten, 6th Grade across 15 counties)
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

# Load Arizona FIPS lookup (State = "04", 15 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
az_fips <- all_fips %>%
  filter(state == "AZ", nchar(geography) == 5) %>%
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

query_pbi_semantic <- function(apim_url, resource_key, main_entity, grp_cols = character(), measures = list(), top_n = 30000L) {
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

  from_list <- list(list(Name = "t", Entity = main_entity, Type = 0L))
  meas_ents <- unique(vapply(measures, function(m) m$entity, character(1)))
  alias_map <- setNames("t", main_entity)
  for (me_ent in meas_ents) {
    if (!(me_ent %in% names(alias_map))) {
      al <- paste0("m", length(alias_map))
      alias_map[[me_ent]] <- al
      from_list[[length(from_list) + 1L]] <- list(Name = al, Entity = me_ent, Type = 0L)
    }
  }

  select_items <- list()
  out_names <- character()
  for (gc in grp_cols) {
    select_items[[length(select_items) + 1L]] <- list(
      Column = list(Expression = list(SourceRef = list(Source = "t")), Property = gc),
      Name = gc
    )
    out_names <- c(out_names, gc)
  }
  for (m in measures) {
    src <- alias_map[[m$entity]]
    select_items[[length(select_items) + 1L]] <- list(
      Measure = list(Expression = list(SourceRef = list(Source = src)), Property = m$prop),
      Name = m$name
    )
    out_names <- c(out_names, m$name)
  }

  payload <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(
        SemanticQueryDataShapeCommand = list(
          Query = list(Version = 2L, From = from_list, Select = select_items),
          Binding = list(
            Primary = list(Groupings = list(list(Projections = I(0:(length(select_items) - 1L))))),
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

  n_cols <- length(out_names)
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
  names(mat) <- out_names
  as_tibble(mat)
}

cat("Fetching Arizona IDR School & Childcare county & state coverage...\n")
rk_idr <- "1a392948-7793-4094-a531-063175c2315d"
idr_measures <- list(
  list(entity = "AIPO_IDR", prop = "% Immune",                           name = "pct_immune"),
  list(entity = "AIPO_IDR", prop = "% Medical Exempt",                   name = "pct_med"),
  list(entity = "AIPO_IDR", prop = "% Exempt from all vaccines",         name = "pct_ex_all"),
  list(entity = "AIPO_IDR", prop = "EnrolledCount_Vaccine_Status_Level", name = "enrolled")
)

raw_idr_co <- query_pbi_semantic(apim_base, rk_idr, "AIPO_IDR", c("School_Year", "COUNTY", "Grade", "Vaccine"), idr_measures)
raw_idr_st <- query_pbi_semantic(apim_base, rk_idr, "AIPO_IDR", c("School_Year", "Grade", "Vaccine"), idr_measures) %>%
  mutate(COUNTY = "ARIZONA")
raw_idr <- bind_rows(raw_idr_co, raw_idr_st)
vroom::vroom_write(raw_idr, "raw/az_idr_school.csv.gz", delim = ",")

idr_vax_map <- c(
  "DTaP"                     = "schoolvax_dtap_rate",
  "Tdap"                     = "schoolvax_tdap_rate",
  "Polio"                    = "schoolvax_polio_rate",
  "Measles, Mumps, Rubella"  = "schoolvax_mmr_rate",
  "Haemophilus influenzae b" = "schoolvax_hib_rate",
  "Hepatitis A"              = "schoolvax_hepa_rate",
  "Hepatitis B"              = "schoolvax_hepb_rate",
  "Varicella"                = "schoolvax_varicella_rate",
  "Meningococcal ACWY"       = "schoolvax_meningococcal_rate"
)

idr_cleaned <- raw_idr %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(COUNTY, "\\s+COUNTY$"))),
    start_yr = suppressWarnings(as.integer(substr(School_Year, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = case_when(
      Grade == "Childcare"    ~ "Child Care",
      Grade == "Kindergarten" ~ "Kindergarten",
      Grade == "6th Grade"    ~ "Grade 6",
      TRUE ~ str_squish(Grade)
    ),
    measure = idr_vax_map[str_squish(Vaccine)],
    val = round(suppressWarnings(as.numeric(pct_immune)) * 100, 2),
    med_rate = round(suppressWarnings(as.numeric(pct_med)) * 100, 2),
    ex_all_rate = round(suppressWarnings(as.numeric(pct_ex_all)) * 100, 2),
    enrollment = suppressWarnings(as.numeric(enrolled))
  ) %>%
  left_join(az_fips, by = "county_clean") %>%
  mutate(geography = ifelse(county_clean == "ARIZONA", "04", geography)) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(measure))

idr_meta <- idr_cleaned %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = max(enrollment, na.rm = TRUE),
    schoolvax_total_exempt_med_rate = first(na.omit(med_rate)),
    schoolvax_total_exempt_all_rate = first(na.omit(ex_all_rate)),
    .groups = "drop"
  ) %>%
  mutate(enrollment = ifelse(is.infinite(enrollment), NA_real_, enrollment))

data_school <- idr_cleaned %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  left_join(idr_meta, by = c("geography", "time", "age")) %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(raw_idr),
  hash = digest::digest(raw_idr)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Arizona AZDHS IDR School & Childcare survey ingestion complete!\n")
