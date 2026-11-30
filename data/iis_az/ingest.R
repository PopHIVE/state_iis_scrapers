# =============================================================================
# Arizona State Immunization Information System (ASIIS) Ingestion
# Source: AZDHS ASIIS Respiratory Season Immunization Dashboard (Power BI US Gov)
#   rk = ddc57bff-c696-4ceb-bebf-b2fd880d3110 (Flu across 6 seasons, COVID-19, RSV)
# Note: AZDHS Immunization Data Reports (IDR) School & Childcare survey data
#   have been separated into schoolvax/schoolvax_az.
# =============================================================================

library(dplyr)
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

# Flexible Power BI SemanticQuery helper supporting group columns + DAX Measures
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

# =============================================================================
# ASIIS Respiratory Immunizations (Flu 6 Seasons, COVID-19, RSV)
# =============================================================================
cat("Fetching Arizona ASIIS Respiratory Immunization county & state metrics...\n")
rk_resp <- "ddc57bff-c696-4ceb-bebf-b2fd880d3110"

# Fetch dynamic season labels from 'All Measures'
lbl_df <- query_pbi_semantic(
  apim_base, rk_resp, "All Measures", character(),
  list(
    list(entity = "All Measures", prop = "Season Label Current", name = "s0"),
    list(entity = "All Measures", prop = "Season Label -1",      name = "s1"),
    list(entity = "All Measures", prop = "Season Label -2",      name = "s2"),
    list(entity = "All Measures", prop = "Season Label -3",      name = "s3"),
    list(entity = "All Measures", prop = "Season Label -4",      name = "s4"),
    list(entity = "All Measures", prop = "Season Label -5",      name = "s5"),
    list(entity = "All Measures", prop = "As Of Date",           name = "as_of")
  )
)

resp_measures <- list(
  list(entity = "All Measures", prop = "Population Current Season",     name = "pop_s0"),
  list(entity = "All Measures", prop = "Flu Season Complete",           name = "flu_cnt_s0"),
  list(entity = "All Measures", prop = "Flu Season Coverage %",         name = "flu_pct_s0"),
  list(entity = "All Measures", prop = "COVID Season Complete",         name = "cov_cnt_s0"),
  list(entity = "All Measures", prop = "COVID Season Coverage %",       name = "cov_pct_s0"),
  list(entity = "All Measures", prop = "RSV Current Protection",        name = "rsv_cnt_s0"),
  list(entity = "All Measures", prop = "RSV Protection %",              name = "rsv_pct_s0"),
  list(entity = "All Measures", prop = "Population Season -1",          name = "pop_s1"),
  list(entity = "All Measures", prop = "Flu Prev Season Complete",      name = "flu_cnt_s1"),
  list(entity = "All Measures", prop = "Flu Prev Season Coverage %",    name = "flu_pct_s1"),
  list(entity = "All Measures", prop = "COVID Prev Season Complete",    name = "cov_cnt_s1"),
  list(entity = "All Measures", prop = "Population Season -2",          name = "pop_s2"),
  list(entity = "All Measures", prop = "Flu Prev Season -2 Complete",   name = "flu_cnt_s2"),
  list(entity = "All Measures", prop = "Flu Prev Season -2 Coverage %", name = "flu_pct_s2"),
  list(entity = "All Measures", prop = "Population Season -3",          name = "pop_s3"),
  list(entity = "All Measures", prop = "Flu Prev Season -3 Complete",   name = "flu_cnt_s3"),
  list(entity = "All Measures", prop = "Flu Prev Season -3 Coverage %", name = "flu_pct_s3"),
  list(entity = "All Measures", prop = "Population Season -4",          name = "pop_s4"),
  list(entity = "All Measures", prop = "Flu Prev Season -4 Complete",   name = "flu_cnt_s4"),
  list(entity = "All Measures", prop = "Flu Prev Season -4 Coverage %", name = "flu_pct_s4"),
  list(entity = "All Measures", prop = "Population Season -5",          name = "pop_s5"),
  list(entity = "All Measures", prop = "Flu Prev Season -5 Complete",   name = "flu_cnt_s5"),
  list(entity = "All Measures", prop = "Flu Prev Season -5 Coverage %", name = "flu_pct_s5")
)

raw_az_co <- query_pbi_semantic(apim_base, rk_resp, "Demographics_Den", c("County"), resp_measures)
raw_az_st <- query_pbi_semantic(apim_base, rk_resp, "All Measures", character(), resp_measures) %>%
  mutate(County = "ARIZONA")
raw_az_resp <- bind_rows(raw_az_co, raw_az_st)
vroom::vroom_write(raw_az_resp, "raw/az_asiis_respiratory.csv.gz", delim = ",")

s_labels <- as.character(unlist(lbl_df[1, paste0("s", 0:5)]))
parse_season_end <- function(sl) {
  ey <- suppressWarnings(as.integer(str_match(sl, "-([0-9]{2,4})")[, 2]))
  if (is.na(ey)) return(as.character(Sys.Date()))
  if (ey < 100) ey <- 2000L + ey
  sprintf("%04d-05-31", ey)
}

resp_rows <- list()
for (k in 0:5) {
  sl <- s_labels[k + 1L]
  if (is.na(sl) || !nzchar(sl)) sl <- sprintf("Season -%d", k)
  tm <- parse_season_end(sl)
  pop_col <- paste0("pop_s", k)
  flu_c   <- paste0("flu_cnt_s", k)
  flu_p   <- paste0("flu_pct_s", k)
  cov_c   <- if (paste0("cov_cnt_s", k) %in% names(raw_az_resp)) paste0("cov_cnt_s", k) else NULL
  cov_p   <- if (paste0("cov_pct_s", k) %in% names(raw_az_resp)) paste0("cov_pct_s", k) else NULL
  rsv_c   <- if (paste0("rsv_cnt_s", k) %in% names(raw_az_resp)) paste0("rsv_cnt_s", k) else NULL
  rsv_p   <- if (paste0("rsv_pct_s", k) %in% names(raw_az_resp)) paste0("rsv_pct_s", k) else NULL

  resp_rows[[length(resp_rows) + 1L]] <- raw_az_resp %>%
    mutate(
      county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
      season = sl,
      time = tm,
      iis_pop         = suppressWarnings(as.numeric(.data[[pop_col]])),
      iis_flu_count   = suppressWarnings(as.numeric(.data[[flu_c]])),
      iis_flu_rate    = round(suppressWarnings(as.numeric(.data[[flu_p]])) * 100, 2),
      iis_covid_count = if (!is.null(cov_c)) suppressWarnings(as.numeric(.data[[cov_c]])) else NA_real_,
      iis_covid_rate  = if (!is.null(cov_p)) round(suppressWarnings(as.numeric(.data[[cov_p]])) * 100, 2) else NA_real_,
      iis_rsv_count   = if (!is.null(rsv_c)) suppressWarnings(as.numeric(.data[[rsv_c]])) else NA_real_,
      iis_rsv_rate    = if (!is.null(rsv_p)) round(suppressWarnings(as.numeric(.data[[rsv_p]])) * 100, 2) else NA_real_
    ) %>%
    left_join(az_fips, by = "county_clean") %>%
    mutate(
      geography = ifelse(county_clean == "ARIZONA", "04", geography),
      iis_covid_rate = ifelse(is.na(iis_covid_rate) & !is.na(iis_covid_count) & iis_pop > 0,
                              round(iis_covid_count / iis_pop * 100, 2), iis_covid_rate)
    ) %>%
    filter(!is.na(geography)) %>%
    select(geography, time, season, iis_pop, iis_flu_count, iis_flu_rate, iis_covid_count, iis_covid_rate, iis_rsv_count, iis_rsv_rate)
}

data_resp <- bind_rows(resp_rows) %>%
  arrange(geography, time, season)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(raw_az_resp)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Arizona ASIIS respiratory ingestion complete!\n")
