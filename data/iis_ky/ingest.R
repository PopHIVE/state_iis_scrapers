# =============================================================================
# Kentucky Immunization Registry (KYIR) Data Ingestion
# Source: Kentucky Cabinet for Health and Family Services (CHFS) KYIR Dashboard
#   https://dashboard.chfs.ky.gov/views/KYIRDashboard/2YearOldKYIRImmunizationRates
#   Cohorts: 2 Years, 6 Years, 13 Years, 17 Years, 65+ Years (120 Counties + State)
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

# Load Kentucky FIPS lookup (State = "21", 120 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ky_fips <- all_fips %>%
  filter(state == "KY", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

parse_vizql_chunks <- function(txt) {
  pos <- 1L
  n <- nchar(txt)
  chunks <- list()
  while (pos <= n) {
    rem <- substr(txt, pos, min(pos + 30L, n))
    m <- regexpr("^[0-9]+;", rem)
    if (m == -1L) break
    mlen <- attr(m, "match.length")
    byte_len <- as.integer(substr(rem, 1L, mlen - 1L))
    json_start <- pos + mlen
    json_str <- substr(txt, json_start, json_start + byte_len - 1L)
    chunks[[length(chunks) + 1L]] <- jsonlite::fromJSON(json_str, simplifyVector = FALSE)
    pos <- json_start + byte_len
  }
  chunks
}

build_type_vals <- function(segs) {
  type_vals <- list()
  seg_keys <- names(segs)
  seg_keys <- seg_keys[order(suppressWarnings(as.integer(seg_keys)))]
  for (sk in seg_keys) {
    seg_obj <- segs[[sk]]
    if (is.null(seg_obj) || is.null(seg_obj$dataColumns)) next
    for (dc in seg_obj$dataColumns) {
      dt <- dc$dataType
      vals <- as.character(unlist(lapply(dc$dataValues, function(x) ifelse(is.null(x), NA_character_, as.character(x)))))
      type_vals[[dt]] <- c(type_vals[[dt]], vals)
    }
  }
  type_vals
}

decode_pane_columns <- function(pcd, type_vals) {
  if (is.null(pcd)) return(NULL)
  viz_cols <- pcd$vizDataColumns
  pane_cols <- pcd$paneColumnsList[[1]]$vizPaneColumns
  out <- list()
  for (vc in viz_cols) {
    cap <- vc$fieldCaption
    if (is.null(cap) || !nzchar(cap)) next
    c_idx <- vc$columnIndices[[1]] + 1L
    pc <- pane_cols[[c_idx]]
    dt <- ifelse(is.null(vc$dataType), "cstring", vc$dataType)
    v_idxs <- unlist(pc$valueIndices)
    a_idxs <- unlist(pc$aliasIndices)
    if (length(v_idxs) > 0) {
      pool <- type_vals[[dt]]
      vals <- vapply(v_idxs, function(ix) pool[ix + 1L], character(1))
    } else if (length(a_idxs) > 0) {
      dt_pool <- type_vals[[dt]]
      cs_pool <- type_vals[["cstring"]]
      vals <- vapply(a_idxs, function(ix) {
        if (ix < 0L) cs_pool[(-1L - ix) + 1L] else dt_pool[ix + 1L]
      }, character(1))
    } else {
      next
    }
    out[[str_squish(cap)]] <- vals
  }
  lens <- vapply(out, length, integer(1))
  if (length(lens) == 0) return(NULL)
  target_n <- max(lens)
  out <- out[lens == target_n]
  as_tibble(out)
}

map_ky_vaccine <- function(v) {
  vl <- tolower(str_squish(v))
  case_when(
    grepl("completed series", vl)            ~ "iis_7series_rate",
    grepl("dtap", vl)                        ~ "iis_dtap_rate",
    grepl("polio", vl)                       ~ "iis_polio_rate",
    grepl("mmr", vl)                         ~ "iis_mmr_rate",
    grepl("hib", vl)                         ~ "iis_hib_rate",
    grepl("hep b|hepb", vl)                  ~ "iis_hepb_rate",
    grepl("hep a|hepa", vl)                  ~ "iis_hepa_rate",
    grepl("varicella", vl)                   ~ "iis_varicella_rate",
    grepl("pcv", vl)                         ~ "iis_pcv_rate",
    grepl("tdap", vl)                        ~ "iis_tdap_rate",
    grepl("meningococcal", vl)               ~ "iis_meningococcal_rate",
    grepl("hpv.*1|hpv 1", vl)                ~ "iis_hpv_1dose_rate",
    grepl("hpv.*2|hpv 2", vl)                ~ "iis_hpv_rate",
    grepl("pneumococcal|pnuemococcal", vl)   ~ "iis_pneumococcal_rate",
    TRUE                                     ~ NA_character_
  )
}

cohorts <- list(
  list(
    age = "2 Years",
    view = "2YearOldKYIRImmunizationRates",
    state_sh = "2 Year Old State Vaccination Rates ",
    county_sh = "2 Year Old Vaccination Rates (All Data)",
    yr_fn = "[federated.0einh9c1mvc4cn140x07814gfbgu].[none:Year (2 Year Old):nk]"
  ),
  list(
    age = "6 Years",
    view = "6YearOldKYIRImmunizationRates",
    state_sh = "6 Year Old State Vaccination Rate",
    county_sh = "6 Year Old Vaccination Rates All Data",
    yr_fn = "[federated.0einh9c1mvc4cn140x07814gfbgu].[none:Year (6 Year Old):nk]"
  ),
  list(
    age = "13 Years",
    view = "13YearOldKYIRImmunizationRates",
    state_sh = "13 Year Old State Vaccination Rates",
    county_sh = "13 Year Old Vaccination Rates (All Data)",
    yr_fn = "[federated.0einh9c1mvc4cn140x07814gfbgu].[none:Year (13 Year Old):nk]"
  ),
  list(
    age = "17 Years",
    view = "17YearOldKYIRImmunizationRates",
    state_sh = "17 Year Old Overall State Data",
    county_sh = "17 Year Old Vaccination All Data",
    yr_fn = "[federated.0einh9c1mvc4cn140x07814gfbgu].[none:Year (17 Year Old):nk]"
  ),
  list(
    age = "65+ Years",
    view = "65YearOldKYIRImmunizationRates",
    state_sh = "65+ Overall State Data",
    county_sh = "65+ Year Old All Data",
    yr_fn = "[federated.0einh9c1mvc4cn140x07814gfbgu].[none:Year (65+):nk]"
  )
)

ky_base <- "https://dashboard.chfs.ky.gov"
ua_str  <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

all_long <- list()

for (coh in cohorts) {
  cat("Fetching KYIR cohort:", coh$age, "(", coh$view, ")...\n")
  h <- httr::handle(ky_base)
  r_start <- httr::POST(
    paste0(ky_base, "/vizql/w/KYIRDashboard/v/", coh$view, "/startSession/viewing?:embed=y&:showVizHome=no"),
    body = "",
    encode = "raw",
    handle = h,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(
      "Accept" = "application/json",
      "Tableau-Viz-Path" = "/w/KYIRDashboard#0"
    ),
    httr::timeout(40)
  )
  httr::stop_for_status(r_start)
  cfg <- jsonlite::fromJSON(httr::content(r_start, as = "text", encoding = "UTF-8"))
  hdrs_resp <- httr::headers(r_start)
  gsh_idx <- which(tolower(names(hdrs_resp)) == "global-session-header")
  gsh <- if (length(gsh_idx) > 0) hdrs_resp[[gsh_idx[1]]] else ""
  dash_name <- utils::URLdecode(cfg$sheetId)

  req_hdrs <- c("Accept" = "text/javascript", "X-Tsi-Active-Tab" = dash_name)
  if (nzchar(gsh)) req_hdrs["Global-Session-Header"] <- gsh

  r_boot <- httr::POST(
    paste0(ky_base, cfg$vizql_root, "/bootstrapSession/sessions/", cfg$sessionid),
    body = list(sheet_id = dash_name),
    encode = "form",
    handle = h,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(.headers = req_hdrs),
    httr::timeout(60)
  )
  httr::stop_for_status(r_boot)
  boot_txt <- httr::content(r_boot, as = "text", encoding = "UTF-8")
  chunks <- parse_vizql_chunks(boot_txt)

  si <- chunks[[2]]$secondaryInfo$presModelMap
  cur_segs <- si$dataDictionary$presModelHolder$genDataDictionaryPresModel$dataSegments
  boot_pmap <- si$vizData$presModelHolder$genPresModelMapPresModel$presModelMap
  boot_tvals <- build_type_vals(cur_segs)

  # 1. Decode Statewide multi-year rates
  st_pcd <- boot_pmap[[coh$state_sh]]$presModelHolder$genVizDataPresModel$paneColumnsData
  st_df <- decode_pane_columns(st_pcd, boot_tvals)
  names(st_df) <- c("vaccine_raw", "year_raw", "pct_raw")

  years_avail <- sort(unique(suppressWarnings(as.integer(st_df$year_raw))))
  years_avail <- years_avail[!is.na(years_avail)]

  all_long[[length(all_long) + 1L]] <- st_df %>%
    transmute(
      geography = "21",
      year = suppressWarnings(as.integer(year_raw)),
      age = coh$age,
      measure = map_ky_vaccine(vaccine_raw),
      val = round(suppressWarnings(as.numeric(gsub("%", "", pct_raw))), 2)
    ) %>%
    filter(!is.na(year), !is.na(measure), !is.na(val))

  # 2. Iterate each available year via categorical-filter for exact single-year county rates
  boot_co_pcd <- boot_pmap[[coh$county_sh]]$presModelHolder$genVizDataPresModel$paneColumnsData

  for (yr in years_avail) {
    r_cmd <- httr::POST(
      paste0(ky_base, cfg$vizql_root, "/sessions/", cfg$sessionid, "/commands/tabdoc/categorical-filter"),
      body = list(
        visualIdPresModel = jsonlite::toJSON(list(worksheet = coh$county_sh, dashboard = dash_name), auto_unbox = TRUE),
        globalFieldName   = coh$yr_fn,
        membershipTarget  = "filter",
        filterUpdateType  = "filter-replace",
        filterValues      = jsonlite::toJSON(as.character(yr))
      ),
      encode = "form",
      handle = h,
      httr_cfg,
      httr::user_agent(ua_str),
      httr::add_headers(.headers = req_hdrs),
      httr::timeout(45)
    )
    httr::stop_for_status(r_cmd)
    cmd_obj <- jsonlite::fromJSON(httr::content(r_cmd, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
    apm <- cmd_obj$vqlCmdResponse$layoutStatus$applicationPresModel
    new_segs <- apm$dataDictionary$dataSegments
    if (!is.null(new_segs)) {
      for (sk in names(new_segs)) cur_segs[[sk]] <- new_segs[[sk]]
    }
    tvals_yr <- build_type_vals(cur_segs)

    zones <- apm$workbookPresModel$dashboardPresModel$zones
    co_pcd <- NULL
    if (!is.null(zones)) {
      for (zv in zones) {
        if (identical(zv$worksheet, coh$county_sh) && !is.null(zv$presModelHolder$visual$vizData$paneColumnsData)) {
          co_pcd <- zv$presModelHolder$visual$vizData$paneColumnsData
          break
        }
      }
    }
    if (is.null(co_pcd)) co_pcd <- boot_co_pcd

    co_df <- decode_pane_columns(co_pcd, tvals_yr)
    if (is.null(co_df) || ncol(co_df) < 3) next
    names(co_df)[1:3] <- c("county_raw", "measure_raw", "pct_raw")

    co_clean <- co_df %>%
      mutate(
        county_clean = toupper(str_squish(str_remove(county_raw, "\\s+COUNTY$"))),
        year = yr,
        age = coh$age,
        measure = map_ky_vaccine(measure_raw),
        val = round(suppressWarnings(as.numeric(gsub("%", "", pct_raw))), 2)
      ) %>%
      left_join(ky_fips, by = "county_clean") %>%
      filter(!is.na(geography), !is.na(measure), !is.na(val)) %>%
      select(geography, year, age, measure, val)

    all_long[[length(all_long) + 1L]] <- co_clean
  }
}

raw_ky <- bind_rows(all_long)
vroom::vroom_write(raw_ky, "raw/ky_kyir_all.csv.gz", delim = ",")
cat("  Extracted KYIR rows:", nrow(raw_ky), "\n")

data_ky <- raw_ky %>%
  mutate(time = sprintf("%04d-12-31", year)) %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_ky, "standard/data.csv.gz", delim = ",")
cat("Saved KY standard/data.csv.gz:", nrow(data_ky), "rows x", ncol(data_ky), "cols\n")

raw_state <- list(
  rows = nrow(raw_ky),
  hash = digest::digest(raw_ky)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Kentucky KYIR ingestion complete!\n")
