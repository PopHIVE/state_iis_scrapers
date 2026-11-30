# =============================================================================
# Louisiana IIS Data Ingestion
# Source: Louisiana Dept of Health (LDH) — LINKS Immunization Registry
# Page: https://ldh.la.gov/page/childhood-and-teen-vaccination-coverage-dashboard
# Tableau Server: https://laanalytics.la.gov/t/laexternal/views/ImmunizationDashboardConsolidated/
# Data: Parish-level and statewide childhood (7-series + 7 individual antigens,
#       2019–present) and adolescent (10-series + HPV) immunization coverage rates.
# Mechanism:
#   1. Fetch public LDH dashboard page to obtain fresh Connected App JWT token.
#   2. Authenticate via POST /vizportal/api/web/v1/auth/embed/signin (with Origin: https://ldh.la.gov).
#   3. Start VizQL session (POST /vizql/.../startSession/viewing) and extract
#      underlying data tables from bootstrapSession JSON.
# =============================================================================

library(dplyr)
library(tidyr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
ldh_page_url <- "https://ldh.la.gov/page/childhood-and-teen-vaccination-coverage-dashboard"
tableau_server <- "https://laanalytics.la.gov"

# -----------------------------------------------------------------------------
# 1. Fetch fresh Connected App JWT from LDH page & sign in to Tableau Server
# -----------------------------------------------------------------------------
page_resp <- httr::GET(ldh_page_url, httr::user_agent(ua), httr::timeout(60))
if (httr::status_code(page_resp) != 200) {
  stop("Failed to load LDH dashboard page: HTTP ", httr::status_code(page_resp))
}
page_html <- httr::content(page_resp, "text", encoding = "UTF-8")
tok_match <- regmatches(page_html, regexpr('token="[^"]+"', page_html))
if (length(tok_match) == 0) {
  stop("Could not find Connected App JWT token on LDH dashboard page.")
}
jwt_tok <- sub('^token="([^"]+)"$', "\\1", tok_match[1])

handle <- httr::handle(tableau_server)

signin_resp <- httr::POST(
  handle = handle,
  url = paste0(tableau_server, "/vizportal/api/web/v1/auth/embed/signin"),
  body = jsonlite::toJSON(list(siteName = "laexternal", jwt = jwt_tok), auto_unbox = TRUE),
  httr::add_headers(
    "Content-Type" = "application/json",
    "Accept"       = "application/json",
    "Origin"       = "https://ldh.la.gov",
    "Referer"      = "https://ldh.la.gov/"
  ),
  httr::user_agent(ua),
  httr::timeout(60)
)
if (httr::status_code(signin_resp) != 200) {
  stop("Tableau Connected App signin failed: HTTP ", httr::status_code(signin_resp))
}

# -----------------------------------------------------------------------------
# 2. Helper: bootstrap a Tableau view and decode VizQL worksheet columns
# -----------------------------------------------------------------------------
bootstrap_la_view <- function(view_slug) {
  ss_url <- sprintf(
    "%s/vizql/t/laexternal/w/ImmunizationDashboardConsolidated/v/%s/startSession/viewing?:embed=y&:showVizHome=no",
    tableau_server, view_slug
  )
  rss <- httr::POST(
    handle = handle,
    url = ss_url,
    body = "",
    httr::add_headers(
      "Accept"           = "application/json",
      "Tableau-Viz-Path" = "/t/laexternal/w/ImmunizationDashboardConsolidated#0"
    ),
    httr::user_agent(ua),
    httr::timeout(60)
  )
  if (httr::status_code(rss) != 200) {
    stop("startSession failed for ", view_slug, ": HTTP ", httr::status_code(rss))
  }
  cfg <- jsonlite::fromJSON(httr::content(rss, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  gsh <- httr::headers(rss)[["global-session-header"]]
  sid <- cfg$sessionid
  vroot <- cfg$vizql_root
  sheet_id <- utils::URLdecode(cfg$sheetId)

  bs_hdrs <- c("Accept" = "text/javascript", "Content-Type" = "application/x-www-form-urlencoded")
  if (!is.null(gsh) && nchar(gsh) > 0) {
    bs_hdrs["Global-Session-Header"] <- gsh
  }

  rbs <- httr::POST(
    handle = handle,
    url = paste0(tableau_server, vroot, "/bootstrapSession/sessions/", sid),
    body = paste0("sheet_id=", utils::URLencode(sheet_id, reserved = TRUE)),
    httr::add_headers(.headers = bs_hdrs),
    httr::user_agent(ua),
    httr::timeout(60)
  )
  if (httr::status_code(rbs) != 200) {
    stop("bootstrapSession failed for ", view_slug, ": HTTP ", httr::status_code(rbs))
  }
  bbs <- httr::content(rbs, "text", encoding = "UTF-8")

  # Parse length-prefixed JSON chunks: <byte_or_char_len>;<json>
  chunks <- list()
  pos <- 1L
  n_total <- nchar(bbs)
  while (pos <= n_total) {
    rem <- substr(bbs, pos, min(pos + 30L, n_total))
    semi <- regexpr(";", rem, fixed = TRUE)[1]
    if (semi <= 1L) break
    len_str <- substr(rem, 1L, semi - 1L)
    if (!grepl("^[0-9]+$", len_str)) break
    clen <- as.integer(len_str)
    start_j <- pos + semi
    chunk_txt <- substr(bbs, start_j, start_j + clen - 1L)
    chunks[[length(chunks) + 1L]] <- jsonlite::fromJSON(chunk_txt, simplifyVector = FALSE)
    pos <- start_j + clen
  }
  chunks
}

decode_vizql_sheet <- function(chunks, sheet_name) {
  si <- chunks[[2]]$secondaryInfo$presModelMap
  segs <- si$dataDictionary$presModelHolder$genDataDictionaryPresModel$dataSegments
  seg_keys <- names(segs)[order(as.integer(names(segs)))]

  type_vals <- list()
  for (sk in seg_keys) {
    for (dc in segs[[sk]]$dataColumns) {
      dt <- dc$dataType
      vals <- unlist(lapply(dc$dataValues, function(x) if (is.null(x)) NA_character_ else as.character(x)))
      type_vals[[dt]] <- c(type_vals[[dt]], vals)
    }
  }

  pmap <- si$vizData$presModelHolder$genPresModelMapPresModel$presModelMap
  if (is.null(pmap[[sheet_name]])) return(NULL)
  pcd <- pmap[[sheet_name]]$presModelHolder$genVizDataPresModel$paneColumnsData
  viz_cols <- pcd$vizDataColumns
  pane_cols <- pcd$paneColumnsList[[1]]$vizPaneColumns

  cols_out <- list()
  for (vc in viz_cols) {
    cap <- vc$fieldCaption
    if (is.null(cap) || nchar(cap) == 0) next
    c_idx <- vc$columnIndices[[1]] + 1L
    pc <- pane_cols[[c_idx]]
    dt <- if (!is.null(vc$dataType)) vc$dataType else "cstring"
    v_ix <- unlist(pc$valueIndices)
    a_ix <- unlist(pc$aliasIndices)

    if (length(v_ix) > 0) {
      pool <- type_vals[[dt]]
      vals <- pool[v_ix + 1L]
    } else if (length(a_ix) > 0) {
      pool_dt <- type_vals[[dt]]
      pool_cs <- type_vals[["cstring"]]
      vals <- vapply(a_ix, function(ix) {
        if (ix < 0L) pool_cs[(-1L - ix) + 1L] else pool_dt[ix + 1L]
      }, character(1))
    } else {
      next
    }
    cols_out[[cap]] <- vals
  }

  if (length(cols_out) == 0) return(NULL)
  lens <- vapply(cols_out, length, integer(1))
  target_len <- max(lens)
  cols_out <- cols_out[lens == target_len]
  tibble::as_tibble(cols_out, .name_repair = "unique")
}

# -----------------------------------------------------------------------------
# 3. Extract Childhood (7-Series + antigens), Teen (10-Series), and HPV data
# -----------------------------------------------------------------------------
chunks_dl  <- bootstrap_la_view("DownloadData")
chunks_10  <- bootstrap_la_view("10SeriesDashboard")
chunks_hpv <- bootstrap_la_view("HPVSeriesDashboard")

parish_7  <- decode_vizql_sheet(chunks_dl,  "Download Data Parish 7 Series")
state_7   <- decode_vizql_sheet(chunks_dl,  "Download Data State 7 Series")
dot_10    <- decode_vizql_sheet(chunks_10,  "10 Dot Chart")
dot_hpv   <- decode_vizql_sheet(chunks_hpv, "HPV Dot Chart")

infant_map <- c(
  "Series Complete"  = "iis_infant_series_rate",
  "DTaP/DT/Td (>=4)" = "iis_infant_dtap_rate",
  "HEP B (>=3)"      = "iis_infant_hepb_rate",
  "HIB (>=3)"        = "iis_infant_hib_rate",
  "MMR (>=1)"        = "iis_infant_mmr_rate",
  "PNEUMO (>=4)"     = "iis_infant_pcv_rate",
  "POLIO (>=3)"      = "iis_infant_ipv_rate",
  "VARICELLA (>=1)"  = "iis_infant_var_rate"
)

to_pct <- function(x) {
  v <- suppressWarnings(as.numeric(gsub("[%,]", "", x)))
  ifelse(!is.na(v) & v <= 1.0001, round(v * 100, 2), round(v, 2))
}

rows_list <- list()

if (!is.null(parish_7) && nrow(parish_7) > 0) {
  rows_list[[length(rows_list) + 1]] <- parish_7 %>%
    transmute(
      parish_name = trimws(Parish),
      year        = substr(Year, 1, 4),
      col_name    = infant_map[`Immunization Menu`],
      rate        = to_pct(`SUM(Share Immunized)`),
      level       = "parish"
    )
}

if (!is.null(state_7) && nrow(state_7) > 0) {
  rate_col_s7 <- intersect(c("SUM(% Immunized State Fixed)", "SUM(Share Immunized)"), names(state_7))[1]
  rows_list[[length(rows_list) + 1]] <- state_7 %>%
    transmute(
      parish_name = "Louisiana",
      year        = substr(Year, 1, 4),
      col_name    = infant_map[`Immunization Menu`],
      rate        = to_pct(.data[[rate_col_s7]]),
      level       = "state"
    )
}

if (!is.null(dot_10) && nrow(dot_10) > 0 && "Parish" %in% names(dot_10)) {
  yr_col_10 <- intersect(c("YEAR(Year)", "ATTR(Year)"), names(dot_10))[1]
  val_col_10 <- intersect(c("SUM(% Immunized axis)", "AGG(Text State or Parish Value 2)"), names(dot_10))[1]
  rows_list[[length(rows_list) + 1]] <- dot_10 %>%
    transmute(
      parish_name = trimws(Parish),
      year        = substr(.data[[yr_col_10]], 1, 4),
      col_name    = "iis_teen_series_rate",
      rate        = to_pct(.data[[val_col_10]]),
      level       = "parish"
    )
  if ("SUM(% Immunized State Fixed)" %in% names(dot_10)) {
    rows_list[[length(rows_list) + 1]] <- dot_10 %>%
      slice(1) %>%
      transmute(
        parish_name = "Louisiana",
        year        = substr(.data[[yr_col_10]], 1, 4),
        col_name    = "iis_teen_series_rate",
        rate        = to_pct(`SUM(% Immunized State Fixed)`),
        level       = "state"
      )
  }
}

if (!is.null(dot_hpv) && nrow(dot_hpv) > 0 && "Parish" %in% names(dot_hpv)) {
  yr_col_hpv <- intersect(c("ATTR(Year)", "YEAR(Year)"), names(dot_hpv))[1]
  val_col_hpv <- intersect(c("SUM(% Immunized)", "SUM(% Immunized axis)"), names(dot_hpv))[1]
  rows_list[[length(rows_list) + 1]] <- dot_hpv %>%
    transmute(
      parish_name = trimws(Parish),
      year        = substr(.data[[yr_col_hpv]], 1, 4),
      col_name    = "iis_teen_hpv_rate",
      rate        = to_pct(.data[[val_col_hpv]]),
      level       = "parish"
    )
  if ("SUM(% Immunized State Fixed)" %in% names(dot_hpv)) {
    rows_list[[length(rows_list) + 1]] <- dot_hpv %>%
      slice(1) %>%
      transmute(
        parish_name = "Louisiana",
        year        = substr(.data[[yr_col_hpv]], 1, 4),
        col_name    = "iis_teen_hpv_rate",
        rate        = to_pct(`SUM(% Immunized State Fixed)`),
        level       = "state"
      )
  }
}

raw_combined <- bind_rows(rows_list) %>%
  filter(!is.na(col_name), !is.na(rate), grepl("^[0-9]{4}$", year))

vroom::vroom_write(raw_combined, "raw/links_immunizations.csv.gz", delim = ",")
raw_state <- list(hash = unname(tools::md5sum("raw/links_immunizations.csv.gz")))

if (!identical(process$raw_state, raw_state) || !file.exists("standard/data.csv.gz")) {

  all_fips <- vroom::vroom("../../resources/all_fips.csv.gz",
                           show_col_types = FALSE,
                           col_types = list(geography = "c"))

  la_parish_fips <- all_fips %>%
    filter(nchar(geography) == 5, substr(geography, 1, 2) == "22") %>%
    select(geography, geography_name) %>%
    mutate(parish_key = tolower(gsub("[^a-z0-9]", "", sub(" Parish$", "", geography_name))))

  data_standard <- raw_combined %>%
    mutate(parish_key = tolower(gsub("[^a-z0-9]", "", sub(" Parish$", "", parish_name)))) %>%
    left_join(la_parish_fips, by = "parish_key") %>%
    mutate(
      geography = case_when(
        level == "state" | parish_key == "louisiana" ~ "22",
        !is.na(geography) ~ geography,
        TRUE ~ NA_character_
      ),
      time = paste0(year, "-12-31")
    ) %>%
    filter(!is.na(geography), !is.na(time)) %>%
    group_by(geography, time, col_name) %>%
    summarize(rate = mean(rate, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = col_name, values_from = rate) %>%
    arrange(geography, time)

  vroom::vroom_write(data_standard, "standard/data.csv.gz", delim = ",")

  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
