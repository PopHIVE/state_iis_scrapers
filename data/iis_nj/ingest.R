# =============================================================================
# New Jersey Immunization Information System (NJIIS) — Mpox (JYNNEOS) Ingestion
# Source: New Jersey Department of Health (NJDOH) Communicable Disease Service
#   Dashboard:      https://www.nj.gov/health/mpox/dashboard/
#   Token Endpoint: https://dohtableaucloudalbprod.nj.gov/gettableautoken
#   Tableau Cloud:  https://dohdashboardsembed.nj.gov/t/embed-dohdashboards/views/public-MonkeypoxCasesandVaccinations/NJMPXDashboard
# Scope Note: NJDOH publishes active NJIIS registry data publicly solely for
#   Mpox (JYNNEOS) vaccinations (`vax over time` and `vax map` worksheets).
#   Mandatory school immunization survey/audit reports live in schoolvax/schoolvax_nj.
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

# Load New Jersey FIPS lookup (State = "34", 21 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nj_fips <- all_fips %>%
  filter(state == "NJ", nchar(geography) == 5) %>%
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
      vals <- as.character(unlist(lapply(dc$dataValues, function(x) {
        ifelse(is.null(x), NA_character_, as.character(x))
      })))
      type_vals[[dt]] <- c(type_vals[[dt]], vals)
    }
  }
  type_vals
}

decode_ws_pane <- function(pcd, type_vals, pane_idx = 1L) {
  if (is.null(pcd) || length(pcd$paneColumnsList) < pane_idx) return(NULL)
  viz_cols <- pcd$vizDataColumns
  pane_cols <- pcd$paneColumnsList[[pane_idx]]$vizPaneColumns
  cs_pool <- type_vals[["cstring"]]
  out <- list()

  for (vc in viz_cols) {
    cap <- vc$fieldCaption
    if (is.null(cap) || !nzchar(cap)) next
    p_idxs <- unlist(vc$paneIndices)
    c_idxs <- unlist(vc$columnIndices)
    match_pos <- which(p_idxs == (pane_idx - 1L))
    if (length(match_pos) == 0) next
    c_idx <- c_idxs[match_pos[1]] + 1L
    pc <- pane_cols[[c_idx]]
    dt <- ifelse(is.null(vc$dataType) || !nzchar(vc$dataType), "cstring", vc$dataType)
    v_idxs <- unlist(pc$valueIndices)
    a_idxs <- unlist(pc$aliasIndices)

    if (length(v_idxs) > 0) {
      pool <- type_vals[[dt]]
      out[[cap]] <- vapply(v_idxs, function(ix) pool[ix + 1L], character(1))
    } else if (length(a_idxs) > 0) {
      dt_pool <- type_vals[[dt]]
      out[[cap]] <- vapply(a_idxs, function(ix) {
        if (ix < 0L) cs_pool[(-1L - ix) + 1L] else dt_pool[ix + 1L]
      }, character(1))
    }
  }

  lens <- vapply(out, length, integer(1))
  if (length(lens) == 0) return(NULL)
  target_n <- max(lens)
  out <- out[lens == target_n]
  as_tibble(out)
}

to_month_end <- function(dt_chr) {
  d1 <- as.Date(format(as.Date(substr(dt_chr, 1, 10)), "%Y-%m-01"))
  yr <- as.integer(format(d1, "%Y"))
  mo <- as.integer(format(d1, "%m"))
  next_yr <- ifelse(mo == 12L, yr + 1L, yr)
  next_mo <- ifelse(mo == 12L, 1L, mo + 1L)
  as.character(as.Date(sprintf("%04d-%02d-01", next_yr, next_mo)) - 1L)
}

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Step 1: Mint fresh Connected App JWT from NJDOH token broker
cat("Fetching NJDOH Tableau Cloud JWT from dohtableaucloudalbprod.nj.gov...\n")
r_tok <- httr::GET(
  "https://dohtableaucloudalbprod.nj.gov/gettableautoken",
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers("Origin" = "https://www.nj.gov", "Referer" = "https://www.nj.gov/"),
  httr::timeout(30)
)
httr::stop_for_status(r_tok)
nj_jwt <- gsub('^"+|"+$', "", str_trim(httr::content(r_tok, as = "text", encoding = "UTF-8")))

# Step 2: Sign in to Tableau Cloud embed API
nj_orig <- "https://dohdashboardsembed.nj.gov"
site_p  <- "/t/embed-dohdashboards"
wb      <- "public-MonkeypoxCasesandVaccinations"
view    <- "NJMPXDashboard"
vloc    <- paste0(nj_orig, site_p, "/views/", wb, "/", view, "?:embed=y&:showVizHome=no&:redirect=auth")

h <- httr::handle(nj_orig)
httr::GET(
  paste0(nj_orig, site_p, "/views/", wb, "/", view, "?:embed=y"),
  handle = h, httr_cfg, httr::user_agent(ua_str), httr::timeout(30)
)

r_auth <- httr::POST(
  paste0(nj_orig, "/vizportal/api/web/v1/auth/embed/signin"),
  body = jsonlite::toJSON(list(siteName = "embed-dohdashboards", jwt = nj_jwt), auto_unbox = TRUE),
  encode = "raw",
  handle = h,
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers(
    "Content-Type" = "application/json",
    "Accept" = "application/json",
    "Origin" = "https://www.nj.gov",
    "Referer" = "https://www.nj.gov/"
  ),
  httr::timeout(30)
)
httr::stop_for_status(r_auth)

cks <- httr::cookies(h)
xsrf <- if ("XSRF-TOKEN" %in% cks$name) cks$value[cks$name == "XSRF-TOKEN"][1] else ""

# Step 3: Start VizQL session & bootstrap
cat("Bootstrapping NJMPXDashboard VizQL session...\n")
r_start <- httr::POST(
  paste0(nj_orig, "/vizql", site_p, "/w/", wb, "/v/", view, "/startSession/viewing?:embed=y&:showVizHome=no&:redirect=auth"),
  body = "",
  encode = "raw",
  handle = h,
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers(
    "Accept" = "application/json",
    "Content-Type" = "application/x-www-form-urlencoded",
    "Tableau-Viz-Location" = vloc,
    "Origin" = nj_orig,
    "Referer" = vloc
  ),
  httr::timeout(40)
)
httr::stop_for_status(r_start)
ts <- jsonlite::fromJSON(httr::content(r_start, as = "text", encoding = "UTF-8"))
hdrs_resp <- httr::headers(r_start)
gsh_idx <- which(tolower(names(hdrs_resp)) == "global-session-header")
gsh <- if (length(gsh_idx) > 0) hdrs_resp[[gsh_idx[1]]] else ""

cmd_hdrs <- c(
  "Accept" = "text/javascript",
  "Origin" = nj_orig,
  "Referer" = vloc,
  "X-Tsi-Active-Tab" = view
)
if (nzchar(gsh)) cmd_hdrs["Global-Session-Header"] <- gsh
if (nzchar(xsrf)) cmd_hdrs["X-XSRF-TOKEN"] <- xsrf

r_boot <- httr::POST(
  paste0(nj_orig, ts$vizql_root, "/bootstrapSession/sessions/", ts$sessionid),
  body = list(sheet_id = ts$sheetId),
  encode = "form",
  handle = h,
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers(.headers = cmd_hdrs),
  httr::timeout(60)
)
httr::stop_for_status(r_boot)
boot_txt <- httr::content(r_boot, as = "text", encoding = "UTF-8")

chunks <- parse_vizql_chunks(boot_txt)
pmm <- chunks[[2]]$secondaryInfo$presModelMap
segs <- pmm$dataDictionary$presModelHolder$genDataDictionaryPresModel$dataSegments
tvals <- build_type_vals(segs)
viz_desc <- pmm$vizData$presModelHolder$genPresModelMapPresModel$presModelMap

# Extract dashboard "Last updated on MM/DD/YYYY" stamp
upd_match <- str_match(boot_txt, "(?i)Last\\s+updated\\s+on\\s+([0-9]{1,2}/[0-9]{1,2}/[0-9]{4})")
last_updated_dt <- if (!is.na(upd_match[1, 2])) {
  as.character(as.Date(upd_match[1, 2], format = "%m/%d/%Y"))
} else {
  NA_character_
}

# Step 4: Decode strictly NJIIS vaccination worksheets (`vax over time` & `vax map`)
pcd_vot <- viz_desc[["vax over time"]]$presModelHolder$genVizDataPresModel$paneColumnsData
df_vot <- decode_ws_pane(pcd_vot, tvals, pane_idx = 1L)
if (is.null(df_vot) || nrow(df_vot) == 0) {
  stop("Failed to decode 'vax over time' worksheet from NJMPXDashboard.")
}

pcd_vmap <- viz_desc[["vax map"]]$presModelHolder$genVizDataPresModel$paneColumnsData
df_vmap <- decode_ws_pane(pcd_vmap, tvals, pane_idx = 2L)
if (is.null(df_vmap) || nrow(df_vmap) == 0) {
  stop("Failed to decode 'vax map' worksheet from NJMPXDashboard.")
}

if (is.na(last_updated_dt)) {
  last_updated_dt <- max(to_month_end(df_vot$`MONTH(Dtadm)`), na.rm = TRUE)
}
cat("Dashboard Last Updated date:", last_updated_dt, "\n")

# Save combined raw NJIIS vaccination table (compressed .csv.gz)
raw_nj <- bind_rows(
  df_vot %>%
    transmute(
      worksheet = "vax over time",
      geography_label = "New Jersey",
      dose_series = as.character(Vtda),
      month_admin = as.character(`MONTH(Dtadm)`),
      last_updated = last_updated_dt,
      vax_count = suppressWarnings(as.integer(`SUM(vax count)`))
    ),
  df_vmap %>%
    transmute(
      worksheet = "vax map",
      geography_label = as.character(`Cnty Pt`),
      dose_series = "Jynneos_Total_Cumulative",
      month_admin = NA_character_,
      last_updated = last_updated_dt,
      vax_count = suppressWarnings(as.integer(`SUM(vax count)`))
    )
)
vroom::vroom_write(raw_nj, "raw/nj_njiis_mpox.csv.gz", delim = ",")
cat("Saved raw/nj_njiis_mpox.csv.gz:", nrow(raw_nj), "rows\n")

# Step 5: Transform to standardized DCF schema (`standard/data.csv.gz`)
state_monthly <- df_vot %>%
  mutate(
    geography = "34",
    time = to_month_end(`MONTH(Dtadm)`),
    period = "Monthly",
    measure = case_when(
      Vtda == "Jynneos_1" ~ "iis_mpox_dose1_count",
      Vtda == "Jynneos_2" ~ "iis_mpox_dose2_count",
      TRUE ~ NA_character_
    ),
    val = suppressWarnings(as.integer(`SUM(vax count)`))
  ) %>%
  filter(!is.na(time), !is.na(measure)) %>%
  group_by(geography, time, period, measure) %>%
  summarise(val = sum(val, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val, values_fill = 0L) %>%
  mutate(
    iis_mpox_dose1_count = coalesce(as.integer(iis_mpox_dose1_count), 0L),
    iis_mpox_dose2_count = coalesce(as.integer(iis_mpox_dose2_count), 0L),
    iis_mpox_count = iis_mpox_dose1_count + iis_mpox_dose2_count
  )

county_cum <- df_vmap %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(as.character(`Cnty Pt`), "\\s+COUNTY$"))),
    time = last_updated_dt,
    period = "Cumulative",
    iis_mpox_dose1_count = NA_integer_,
    iis_mpox_dose2_count = NA_integer_,
    iis_mpox_count = suppressWarnings(as.integer(`SUM(vax count)`))
  ) %>%
  left_join(nj_fips, by = "county_clean") %>%
  filter(!is.na(geography), !is.na(time)) %>%
  select(geography, time, period, iis_mpox_dose1_count, iis_mpox_dose2_count, iis_mpox_count)

data_nj <- bind_rows(state_monthly, county_cum) %>%
  select(geography, time, period, iis_mpox_dose1_count, iis_mpox_dose2_count, iis_mpox_count) %>%
  arrange(geography, time, period)

vroom::vroom_write(data_nj, "standard/data.csv.gz", delim = ",")
cat("Saved standard/data.csv.gz:", nrow(data_nj), "rows x", ncol(data_nj), "cols\n")

raw_state <- list(
  rows = nrow(raw_nj),
  last_updated = last_updated_dt,
  hash = digest::digest(raw_nj)
)
process$standard_state <- NULL
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("New Jersey NJIIS Mpox ingestion complete!\n")
