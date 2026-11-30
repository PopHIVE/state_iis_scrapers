# =============================================================================
# North Carolina Immunization Registry (NCIR) Respiratory Data Ingestion
# Source: NCDHHS NCIR Respiratory Virus Dashboards (Power BI US Gov Cloud)
#   COVID-19:      b6fbb889-6c7a-4df4-b07e-fda36c4179eb
#   Influenza:     c408703c-d434-4c3f-8e9d-16c8f3fe677c
#   Adult RSV:     6bb3f3c4-009a-4998-be30-e6e3ba9f2d93
#   Pediatric RSV: a55446fd-c17a-4660-b377-ddaeaf4d1e56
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

# Load North Carolina FIPS lookup (State = "37", 100 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nc_fips <- all_fips %>%
  filter(state == "NC", nchar(geography) == 5) %>%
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

# Power BI US Gov server-side aggregation helper (Function = 0 -> Sum)
query_pbi_agg <- function(apim_url, resource_key, table_name, grp_cols, sum_cols, top_n = 30000L) {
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

  select_items <- list()
  out_names <- character()
  for (gc in grp_cols) {
    select_items[[length(select_items) + 1L]] <- list(
      Column = list(Expression = list(SourceRef = list(Source = "t")), Property = gc),
      Name = gc
    )
    out_names <- c(out_names, gc)
  }
  for (sc in sum_cols) {
    select_items[[length(select_items) + 1L]] <- list(
      Aggregation = list(
        Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = sc)),
        Function = 0L
      ),
      Name = paste0("sum_", sc)
    )
    out_names <- c(out_names, paste0("sum_", sc))
  }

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

parse_nc_season_time <- function(s_vec) {
  end_yr <- suppressWarnings(as.integer(str_match(s_vec, "-([0-9]{2,4})")[, 2]))
  end_yr <- ifelse(!is.na(end_yr) & end_yr < 100, 2000L + end_yr, end_yr)
  ifelse(!is.na(end_yr), sprintf("%04d-05-31", end_yr), NA_character_)
}

process_ncir_vax <- function(rk, vax_slug, has_age = TRUE, default_age = "All") {
  grp_agg <- if (has_age) c("nc_county", "respiratory_season", "Age Groups") else c("nc_county", "respiratory_season")
  grp_pop <- if (has_age) c("County", "Age Groups") else c("County")

  agg_df <- query_pbi_agg(apim_base, rk, "ncir_respiratory_aggregate", grp_agg, c("admin_count", "individual_count"))
  pop_df <- query_pbi_agg(apim_base, rk, "Clean Census Data", grp_pop, c("POP"))

  if (!has_age) {
    agg_df$`Age Groups` <- default_age
    pop_df$`Age Groups` <- default_age
  }

  pop_clean <- pop_df %>%
    mutate(
      county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
      age = ifelse(is.na(`Age Groups`) | !nzchar(str_squish(`Age Groups`)), default_age, str_squish(`Age Groups`)),
      pop = suppressWarnings(as.numeric(sum_POP))
    ) %>%
    left_join(nc_fips, by = "county_clean") %>%
    filter(!is.na(geography), !is.na(pop)) %>%
    group_by(geography, age) %>%
    summarise(pop = sum(pop, na.rm = TRUE), .groups = "drop")

  co_clean <- agg_df %>%
    mutate(
      county_clean = toupper(str_squish(str_remove(nc_county, "\\s+COUNTY$"))),
      season = str_squish(respiratory_season),
      time = parse_nc_season_time(season),
      age = ifelse(is.na(`Age Groups`) | !nzchar(str_squish(`Age Groups`)), default_age, str_squish(`Age Groups`)),
      indiv = suppressWarnings(as.numeric(sum_individual_count)),
      doses = suppressWarnings(as.numeric(sum_admin_count))
    ) %>%
    left_join(nc_fips, by = "county_clean") %>%
    filter(!is.na(geography), !is.na(time)) %>%
    group_by(geography, time, season, age) %>%
    summarise(
      indiv = sum(indiv, na.rm = TRUE),
      doses = sum(doses, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(pop_clean, by = c("geography", "age")) %>%
    mutate(
      rate = ifelse(!is.na(pop) & pop > 0, round(pmin(indiv / pop * 100, 100), 2), NA_real_)
    )

  st_clean <- co_clean %>%
    group_by(time, season, age) %>%
    summarise(
      indiv = sum(indiv, na.rm = TRUE),
      doses = sum(doses, na.rm = TRUE),
      pop   = sum(pop, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      geography = "37",
      rate = ifelse(pop > 0, round(pmin(indiv / pop * 100, 100), 2), NA_real_)
    )

  combined <- bind_rows(co_clean, st_clean)
  list(
    raw = agg_df,
    std = combined %>%
      rename(
        !!paste0("iis_", vax_slug, "_count")       := indiv,
        !!paste0("iis_", vax_slug, "_doses_count") := doses,
        !!paste0("iis_", vax_slug, "_pop")         := pop,
        !!paste0("iis_", vax_slug, "_rate")        := rate
      )
  )
}

cat("Fetching North Carolina NCIR COVID-19, Flu, Adult RSV, and Pediatric RSV...\n")
res_cov  <- process_ncir_vax("b6fbb889-6c7a-4df4-b07e-fda36c4179eb", "covid", has_age = TRUE)
res_flu  <- process_ncir_vax("c408703c-d434-4c3f-8e9d-16c8f3fe677c", "flu",   has_age = TRUE)
res_rsva <- process_ncir_vax("6bb3f3c4-009a-4998-be30-e6e3ba9f2d93", "rsv",   has_age = FALSE, default_age = "60+ Years")

raw_rsvp <- query_pbi_agg(
  apim_base, "a55446fd-c17a-4660-b377-ddaeaf4d1e56", "rsv_demographics",
  c("county_of_residence", "resp_season"), c("total_administrations", "total_population")
)

rsvp_co <- raw_rsvp %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(county_of_residence, "\\s+COUNTY$"))),
    season = str_squish(resp_season),
    time = parse_nc_season_time(season),
    age = "Infants / Pediatric",
    iis_rsv_infant_count = suppressWarnings(as.numeric(sum_total_administrations)),
    iis_rsv_infant_pop   = suppressWarnings(as.numeric(sum_total_population))
  ) %>%
  left_join(nc_fips, by = "county_clean") %>%
  filter(!is.na(geography), !is.na(time)) %>%
  group_by(geography, time, season, age) %>%
  summarise(
    iis_rsv_infant_count = sum(iis_rsv_infant_count, na.rm = TRUE),
    iis_rsv_infant_pop   = sum(iis_rsv_infant_pop, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    iis_rsv_infant_rate = ifelse(iis_rsv_infant_pop > 0,
                                 round(pmin(iis_rsv_infant_count / iis_rsv_infant_pop * 100, 100), 2), NA_real_)
  )

rsvp_st <- rsvp_co %>%
  group_by(time, season, age) %>%
  summarise(
    iis_rsv_infant_count = sum(iis_rsv_infant_count, na.rm = TRUE),
    iis_rsv_infant_pop   = sum(iis_rsv_infant_pop, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    geography = "37",
    iis_rsv_infant_rate = ifelse(iis_rsv_infant_pop > 0,
                                 round(pmin(iis_rsv_infant_count / iis_rsv_infant_pop * 100, 100), 2), NA_real_)
  )

vroom::vroom_write(res_cov$raw,  "raw/nc_ncir_covid.csv.gz", delim = ",")
vroom::vroom_write(res_flu$raw,  "raw/nc_ncir_flu.csv.gz", delim = ",")
vroom::vroom_write(res_rsva$raw, "raw/nc_ncir_rsv_adult.csv.gz", delim = ",")
vroom::vroom_write(raw_rsvp,     "raw/nc_ncir_rsv_ped.csv.gz", delim = ",")

data_resp <- res_cov$std %>%
  full_join(res_flu$std,  by = c("geography", "time", "season", "age")) %>%
  full_join(res_rsva$std, by = c("geography", "time", "season", "age")) %>%
  full_join(bind_rows(rsvp_co, rsvp_st), by = c("geography", "time", "season", "age")) %>%
  arrange(geography, time, season, age)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(data_resp)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("North Carolina NCIR ingestion complete!\n")
