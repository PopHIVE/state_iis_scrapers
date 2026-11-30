# =============================================================================
# Rhode Island Child & Adult Immunization Registry (RICAIR) Ingestion
# Source: Rhode Island Department of Health (RIDOH) RICAIR Immunization Data Hub
#   https://ricair-data-rihealth.hub.arcgis.com/pages/home
#   Power BI US Gov Cloud APIM: https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net
#   1. Routine Children/Teens 0-18 & Adults 50+: 573884c1-7160-4b3d-b1f3-8c2bf883f8ed & f073e095-28a3-44a9-a8da-8084c2d262dd
#   2. Respiratory Flu & COVID-19:               474fcee3-66d9-4783-b9e0-937d45660c02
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

cat("Fetching Rhode Island RICAIR Children 0-18, Adults 50+, and Respiratory tables...\n")
raw_c18 <- query_pbi_table(
  apim_base, "573884c1-7160-4b3d-b1f3-8c2bf883f8ed", "Sheet1",
  c("Year", "Age", "vaccine", "RE", "coverage", "Percent")
)
raw_a50 <- query_pbi_table(
  apim_base, "f073e095-28a3-44a9-a8da-8084c2d262dd", "OVER 50_CUMS",
  c("vaccine", "category", "level", "site", "numbadmin", "PERCENT")
)
raw_resp <- query_pbi_table(
  apim_base, "474fcee3-66d9-4783-b9e0-937d45660c02", "PBI_flu_COV_CURRENT YR",
  c("vaccine", "age_grp", "category", "level", "total_counts", "denom", "pct_vacc")
)

vroom::vroom_write(raw_c18, "raw/ri_ricair_0_18.csv.gz", delim = ",")
vroom::vroom_write(raw_a50, "raw/ri_ricair_50plus.csv.gz", delim = ",")
vroom::vroom_write(raw_resp, "raw/ri_ricair_respiratory.csv.gz", delim = ",")

ricair_vax_map <- function(v) {
  vl <- tolower(str_squish(v))
  case_when(
    grepl("4:3:1|series", vl)     ~ "iis_7series_rate",
    grepl("dtap", vl)             ~ "iis_dtap_rate",
    grepl("tdap", vl)             ~ "iis_tdap_rate",
    grepl("polio|ipv", vl)        ~ "iis_polio_rate",
    grepl("mmr", vl)              ~ "iis_mmr_rate",
    grepl("hib", vl)              ~ "iis_hib_rate",
    grepl("hep.*b", vl)           ~ "iis_hepb_rate",
    grepl("hep.*a", vl)           ~ "iis_hepa_rate",
    grepl("varicella", vl)        ~ "iis_varicella_rate",
    grepl("pcv|pneumo", vl)       ~ "iis_pneumococcal_rate",
    grepl("rota", vl)             ~ "iis_rotavirus_rate",
    grepl("mening|mcv", vl)       ~ "iis_meningococcal_rate",
    grepl("hpv", vl)              ~ "iis_hpv_rate",
    grepl("shing|zoster", vl)     ~ "iis_zoster_rate",
    grepl("rsv", vl)              ~ "iis_rsv_rate",
    grepl("flu|influenza", vl)    ~ "iis_flu_rate",
    grepl("covid", vl)            ~ "iis_covid_rate",
    TRUE                          ~ NA_character_
  )
}

c18_clean <- raw_c18 %>%
  filter(
    is.na(RE) | toupper(str_squish(RE)) %in% c("ALL", "OVERALL", "TOTAL", ""),
    is.na(coverage) | toupper(str_squish(coverage)) %in% c("ALL", "OVERALL", "TOTAL", "")
  ) %>%
  mutate(
    geography = "44",
    yr = suppressWarnings(as.integer(str_extract(Year, "20[0-9]{2}"))),
    time = sprintf("%04d-12-31", yr),
    age = str_squish(Age),
    col = ricair_vax_map(vaccine),
    val = scale_pct(Percent)
  ) %>%
  filter(!is.na(yr), !is.na(col), !is.na(val)) %>%
  select(geography, time, age, col, val)

if (nrow(c18_clean) == 0 && nrow(raw_c18) > 0) {
  c18_clean <- raw_c18 %>%
    mutate(
      geography = "44",
      yr = suppressWarnings(as.integer(str_extract(Year, "20[0-9]{2}"))),
      time = sprintf("%04d-12-31", yr),
      age = str_squish(Age),
      col = ricair_vax_map(vaccine),
      val = scale_pct(Percent)
    ) %>%
    filter(!is.na(yr), !is.na(col), !is.na(val)) %>%
    group_by(geography, time, age, col) %>%
    summarise(val = round(mean(val, na.rm = TRUE), 2), .groups = "drop")
}

cur_yr_str <- sprintf("%04d-12-31", as.integer(format(Sys.Date(), "%Y")))
a50_clean <- raw_a50 %>%
  filter(toupper(str_squish(category)) %in% c("OVERALL", "TOTAL", "STATE", "ALL") |
           toupper(str_squish(level)) %in% c("OVERALL", "TOTAL", "RHODE ISLAND", "ALL")) %>%
  mutate(
    geography = "44",
    time = cur_yr_str,
    age = "50+ Years",
    col = ricair_vax_map(vaccine),
    val = scale_pct(PERCENT)
  ) %>%
  filter(!is.na(col), !is.na(val)) %>%
  select(geography, time, age, col, val)

resp_clean <- raw_resp %>%
  filter(is.na(category) | toupper(str_squish(category)) %in% c("OVERALL", "TOTAL", "ALL", "AGE", "STATE", "")) %>%
  mutate(
    geography = "44",
    time = cur_yr_str,
    age = ifelse(is.na(age_grp) | !nzchar(str_squish(age_grp)), "All", str_squish(age_grp)),
    col = ricair_vax_map(vaccine),
    val = scale_pct(pct_vacc)
  ) %>%
  filter(!is.na(col), !is.na(val)) %>%
  select(geography, time, age, col, val)

data_routine <- bind_rows(c18_clean, a50_clean, resp_clean) %>%
  group_by(geography, time, age, col) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  hash = digest::digest(list(raw_c18, raw_a50, raw_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Rhode Island RICAIR ingestion complete!\n")
