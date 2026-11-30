# =============================================================================
# Oklahoma State Immunization Information System (OSIIS) Data Ingestion
# Source 1: OSDH OSIIS 3-Year-Old 7-Vaccine Series Dashboard (Power BI US Gov)
#   rk = 75d3e1a6-a719-4430-8996-797611726bf5 (77 Counties + State)
# Source 2: OSDH OSIIS Adult 18+ Flu & COVID-19 Dashboard (Power BI US Gov)
#   rk = 7b526387-5825-4c21-916f-0846ff235536 (77 Counties + State)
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

# Load Oklahoma FIPS lookup (State = "40", 77 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ok_fips <- all_fips %>%
  filter(state == "OK", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

apim_va <- "https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net"
ua_str  <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

get_pbi_model_id <- function(apim, rk) {
  r <- httr::GET(
    paste0(apim, "/public/reports/", rk, "/modelsAndExploration?preferReadOnlySession=true"),
    httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = rk),
    httr::timeout(45)
  )
  httr::stop_for_status(r)
  jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$models[[1]]$id
}

decode_dsr_dm0 <- function(ds, out_names) {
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
    if (!is.null(item$M0) && is.null(item$C)) {
      for (col_i in seq_len(n_cols)) {
        mv <- item[[paste0("M", col_i - 1L)]]
        mat[[col_i]][r_i] <- ifelse(is.null(mv), NA_character_, as.character(mv))
      }
      next
    }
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

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

clean_ok_county_str <- function(x) {
  c_up <- toupper(str_squish(as.character(x)))
  c_up <- str_remove(c_up, ",\\s*(OKLAHOMA|OK).*$")
  c_up <- str_remove(c_up, "\\s+COUNTY.*$")
  c_up <- str_remove_all(c_up, "[^A-Z0-9 ]")
  c_up <- str_squish(c_up)
  ifelse(c_up == "LEFLORE", "LE FLORE", c_up)
}

# =============================================================================
# PART 1: OSIIS 3-Year-Old 7-Series (77 Counties + State)
# =============================================================================
cat("Fetching Oklahoma OSIIS 3-Year-Old 7-Vaccine Series (77 Counties + State)...\n")
rk_7s <- "75d3e1a6-a719-4430-8996-797611726bf5"
mid_7s <- get_pbi_model_id(apim_va, rk_7s)

meas_7s <- c(
  "Oklahoma Population 3 Years Old",
  "Seven Series Rate 3 Years Old", "SevenSeries Vaccinations",
  "DTaP Rate 3 Years Old",        "DTaP Vaccinations",
  "Polio Rate 3 Years Old",       "Polio Vaccinations",
  "MMR Rate 3 Years Old",         "MMR Vaccinations",
  "Hib Rate 3 Years Old",         "Hib Vaccinations",
  "HepB Rate 3 Years Old",        "HepB Vaccinations",
  "Varicella Rate 3 Years Old",   "Varicella Vaccinations",
  "Pneumo Rate 3 Years Old",      "Pneumo Vaccinations"
)

query_7s <- function(by_county = TRUE) {
  from_list <- list(
    list(Name = "t", Entity = "SEVENSERIES20251", Type = 0L),
    list(Name = "m", Entity = "Calculations (2)", Type = 0L)
  )
  sel_grp <- if (by_county) list(list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = "County"), Name = "County")) else list()
  sel_m <- lapply(meas_7s, function(mn) list(Measure = list(Expression = list(SourceRef = list(Source = "m")), Property = mn), Name = mn))
  select_items <- c(sel_grp, sel_m)
  out_names <- if (by_county) c("County", meas_7s) else meas_7s

  binding <- if (by_county) {
    list(
      Primary = list(Groupings = list(list(Projections = I(0:(length(select_items) - 1L))))),
      DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 500L))),
      Version = 1L
    )
  } else {
    list(
      Primary = list(Groupings = list(list(Projections = I(0:(length(select_items) - 1L))))),
      Version = 1L
    )
  }

  payload <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
        Query = list(Version = 2L, From = from_list, Select = select_items),
        Binding = binding, ExecutionMetricsKind = 1L
      )))),
      QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(), modelId = mid_7s
  )
  resp <- httr::POST(
    paste0(apim_va, "/public/reports/querydata?synchronous=true"),
    body = jsonlite::toJSON(payload, auto_unbox = TRUE), encode = "raw",
    httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                      "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = rk_7s),
    httr::timeout(45)
  )
  httr::stop_for_status(resp)
  rj <- jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  decode_dsr_dm0(rj$results[[1]]$result$data$dsr$DS[[1]], out_names)
}

raw_7s_co <- query_7s(TRUE)
raw_7s_st <- query_7s(FALSE) %>% mutate(County = "OKLAHOMA")
raw_7s <- bind_rows(raw_7s_co, raw_7s_st)
vroom::vroom_write(raw_7s, "raw/ok_osiis_3yr_7series.csv.gz", delim = ",")

data_routine <- raw_7s %>%
  mutate(
    county_clean = clean_ok_county_str(County)
  ) %>%
  left_join(ok_fips, by = "county_clean") %>%
  mutate(geography = ifelse(toupper(str_squish(County)) == "OKLAHOMA", "40", geography)) %>%
  filter(!is.na(geography)) %>%
  transmute(
    geography,
    time = "2025-01-01",
    age = "36 Months",
    iis_pop = round(suppressWarnings(as.numeric(`Oklahoma Population 3 Years Old`))),
    iis_7series_rate = scale_pct(`Seven Series Rate 3 Years Old`),
    iis_7series_count = round(suppressWarnings(as.numeric(`SevenSeries Vaccinations`))),
    iis_dtap_rate = scale_pct(`DTaP Rate 3 Years Old`),
    iis_dtap_count = round(suppressWarnings(as.numeric(`DTaP Vaccinations`))),
    iis_polio_rate = scale_pct(`Polio Rate 3 Years Old`),
    iis_polio_count = round(suppressWarnings(as.numeric(`Polio Vaccinations`))),
    iis_mmr_rate = scale_pct(`MMR Rate 3 Years Old`),
    iis_mmr_count = round(suppressWarnings(as.numeric(`MMR Vaccinations`))),
    iis_hib_rate = scale_pct(`Hib Rate 3 Years Old`),
    iis_hib_count = round(suppressWarnings(as.numeric(`Hib Vaccinations`))),
    iis_hepb_rate = scale_pct(`HepB Rate 3 Years Old`),
    iis_hepb_count = round(suppressWarnings(as.numeric(`HepB Vaccinations`))),
    iis_varicella_rate = scale_pct(`Varicella Rate 3 Years Old`),
    iis_varicella_count = round(suppressWarnings(as.numeric(`Varicella Vaccinations`))),
    iis_pcv_rate = scale_pct(`Pneumo Rate 3 Years Old`),
    iis_pcv_count = round(suppressWarnings(as.numeric(`Pneumo Vaccinations`)))
  ) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: OSIIS Adult 18+ Flu & COVID-19 (77 Counties + State)
# =============================================================================
cat("Fetching Oklahoma OSIIS Adult 18+ Flu & COVID-19 County totals...\n")
rk_resp <- "7b526387-5825-4c21-916f-0846ff235536"
mid_resp <- get_pbi_model_id(apim_va, rk_resp)

query_ok_resp <- function(entity_nm) {
  select_items <- list(
    list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = "County"), Name = "County"),
    list(Aggregation = list(Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = "Vaccinations")), Function = 0L), Name = "Vaccinations"),
    list(Aggregation = list(Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = "AGE18PLUS_TOT")), Function = 4L), Name = "AGE18PLUS_TOT"),
    list(Aggregation = list(Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = "Administration Date")), Function = 4L), Name = "MaxDate")
  )
  payload <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
        Query = list(Version = 2L, From = list(list(Name = "t", Entity = entity_nm, Type = 0L)), Select = select_items),
        Binding = list(
          Primary = list(Groupings = list(list(Projections = I(0:3)))),
          DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 500L))),
          Version = 1L
        ), ExecutionMetricsKind = 1L
      )))),
      QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(), modelId = mid_resp
  )
  resp <- httr::POST(
    paste0(apim_va, "/public/reports/querydata?synchronous=true"),
    body = jsonlite::toJSON(payload, auto_unbox = TRUE), encode = "raw",
    httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                      "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = rk_resp),
    httr::timeout(45)
  )
  httr::stop_for_status(resp)
  rj <- jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  decode_dsr_dm0(rj$results[[1]]$result$data$dsr$DS[[1]], c("County", "Vaccinations", "AGE18PLUS_TOT", "MaxDate"))
}

parse_pbi_date <- function(x) {
  x_num <- suppressWarnings(as.numeric(x))
  if (!all(is.na(x_num)) && max(x_num, na.rm = TRUE) > 1e11) {
    as.character(as.Date(as.POSIXct(max(x_num, na.rm = TRUE) / 1000, origin = "1970-01-01", tz = "UTC")))
  } else {
    m <- str_extract(as.character(x), "20[0-9]{2}-[0-9]{2}-[0-9]{2}")
    if (any(!is.na(m))) max(m, na.rm = TRUE) else format(Sys.Date(), "%Y-%m-01")
  }
}

raw_flu   <- query_ok_resp("FLU_AND_COUNTY_MERGED1")
raw_covid <- query_ok_resp("COVID_AND_COUNTY_MERGED1 (2)")
vroom::vroom_write(raw_flu,   "raw/ok_osiis_adult_flu.csv.gz", delim = ",")
vroom::vroom_write(raw_covid, "raw/ok_osiis_adult_covid.csv.gz", delim = ",")

resp_date <- max(c(parse_pbi_date(raw_flu$MaxDate), parse_pbi_date(raw_covid$MaxDate)), na.rm = TRUE)

clean_ok_resp <- function(df, slug) {
  co <- df %>%
    mutate(
      county_clean = clean_ok_county_str(County),
      cnt = suppressWarnings(as.numeric(Vaccinations)),
      pop = suppressWarnings(as.numeric(AGE18PLUS_TOT))
    ) %>%
    left_join(ok_fips, by = "county_clean") %>%
    filter(!is.na(geography), !is.na(cnt)) %>%
    group_by(geography) %>%
    summarise(cnt = sum(cnt, na.rm = TRUE), pop = max(pop, na.rm = TRUE), .groups = "drop") %>%
    mutate(rate = ifelse(pop > 0, round(cnt / pop * 100, 2), NA_real_))

  st <- tibble(
    geography = "40",
    cnt = sum(co$cnt, na.rm = TRUE),
    pop = sum(co$pop[is.finite(co$pop)], na.rm = TRUE)
  ) %>% mutate(rate = ifelse(pop > 0, round(cnt / pop * 100, 2), NA_real_))

  both <- bind_rows(co, st) %>% mutate(time = resp_date, age = "18+ Years")
  bind_rows(
    both %>% filter(!is.na(rate)) %>% transmute(geography, time, age, col = paste0("iis_", slug, "_rate"), val = rate),
    both %>% filter(!is.na(cnt))  %>% transmute(geography, time, age, col = paste0("iis_", slug, "_count"), val = cnt),
    both %>% filter(is.finite(pop) & pop > 0) %>% transmute(geography, time, age, col = paste0("iis_", slug, "_pop"), val = pop)
  )
}

data_resp <- bind_rows(
  clean_ok_resp(raw_flu, "flu"),
  clean_ok_resp(raw_covid, "covid")
) %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(data_routine, data_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Oklahoma OSIIS ingestion complete!\n")
