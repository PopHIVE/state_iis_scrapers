# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_nj -> schoolvax/schoolvax_nj)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Mandatory annual Pre-K/Childcare, Kindergarten, and Grade 6 school/facility immunization compliance and exemption survey under N.J.A.C. 8:57-4, distinct from population-level NJIIS registry surveillance.
# =============================================================================
# New Jersey Annual Immunization Status Report (ASR) & NJIIS Audit Dashboard
# Source: NJDOH Communicable Disease Service — Immunization Status/Exemption Reports
#   https://www.nj.gov/health/cd/statistics/imm-status-reports/dashboard_only.shtml
#   Token Endpoint: https://dohtableaucloudalbprod.nj.gov/gettableautoken
#   Tableau Cloud:  https://dohdashboardsembed.nj.gov/t/embed-dohdashboards/views/ASRAuditDashboard_V7_DataTable/DataTable_Dash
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
      vals <- as.character(unlist(lapply(dc$dataValues, function(x) ifelse(is.null(x), NA_character_, as.character(x)))))
      type_vals[[dt]] <- c(type_vals[[dt]], vals)
    }
  }
  type_vals
}

decode_nj_table <- function(pcd, type_vals) {
  if (is.null(pcd)) return(NULL)
  viz_cols <- pcd$vizDataColumns
  pane_cols <- pcd$paneColumnsList[[1]]$vizPaneColumns
  cs_pool <- type_vals[["cstring"]]
  out <- list()

  for (vc in viz_cols) {
    cap <- vc$fieldCaption
    if (is.null(cap) || !nzchar(cap)) next
    c_idx <- vc$columnIndices[[1]] + 1L
    pc <- pane_cols[[c_idx]]
    dt <- ifelse(is.null(vc$dataType), "cstring", vc$dataType)
    v_idxs <- unlist(pc$valueIndices)
    a_idxs <- unlist(pc$aliasIndices)

    if (dt == "tuple") {
      if (length(a_idxs) > 0) {
        vals <- vapply(a_idxs, function(ix) {
          if (ix < 0L) cs_pool[(-1L - ix) + 1L] else cs_pool[ix + 1L]
        }, character(1))
        out[[cap]] <- vals
      }
    } else if (length(v_idxs) > 0) {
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

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Step 1: Mint fresh Connected App JWT from NJDOH token service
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
wb      <- "ASRAuditDashboard_V7_DataTable"
view    <- "DataTable_Dash"
vloc    <- paste0(nj_orig, site_p, "/views/", wb, "/", view, "?:embed=y&:showVizHome=no&:redirect=auth")

h <- httr::handle(nj_orig)
httr::GET(paste0(nj_orig, site_p, "/views/", wb, "/", view, "?:embed=y"), handle = h, httr_cfg, httr::user_agent(ua_str), httr::timeout(30))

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

# Step 3: Start session & bootstrap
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
  "X-Tsi-Active-Tab" = "DataTable_Dash"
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
chunks <- parse_vizql_chunks(httr::content(r_boot, as = "text", encoding = "UTF-8"))
cur_segs <- chunks[[2]]$secondaryInfo$presModelMap$dataDictionary$presModelHolder$genDataDictionaryPresModel$dataSegments

run_nj_cmd <- function(endpoint, body_list) {
  resp <- httr::POST(
    paste0(nj_orig, ts$vizql_root, "/sessions/", ts$sessionid, "/commands/tabdoc/", endpoint),
    body = body_list,
    encode = "form",
    handle = h,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(.headers = cmd_hdrs),
    httr::timeout(45)
  )
  httr::stop_for_status(resp)
  rj <- jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  apm <- rj$vqlCmdResponse$layoutStatus$applicationPresModel
  new_segs <- apm$dataDictionary$dataSegments
  if (!is.null(new_segs)) {
    for (sk in names(new_segs)) {
      if (!is.null(new_segs[[sk]])) cur_segs[[sk]] <<- new_segs[[sk]]
    }
  }
  zones <- apm$workbookPresModel$dashboardPresModel$zones
  if (!is.null(zones) && !is.null(zones[["701"]]$presModelHolder$visual$vizData$paneColumnsData)) {
    return(zones[["701"]]$presModelHolder$visual$vizData$paneColumnsData)
  }
  NULL
}

vis_id_json <- jsonlite::toJSON(list(worksheet = "DataTable_Table", dashboard = "DataTable_Dash"), auto_unbox = TRUE)

# Expand all 21 counties + NJ Overall, and select all ASR + Audit vaccine metrics
cat("Expanding NJ counties and ASR/Audit vaccine metrics...\n")
last_pcd <- run_nj_cmd("categorical-filter-by-index", list(
  visualIdPresModel = vis_id_json,
  globalFieldName   = "[federated.1wbj86g1pwtmes15m8it21vqqp3j].[none:County:nk]",
  membershipTarget  = "filter",
  filterUpdateType  = "filter-all",
  filterIndices     = "[]"
))

pcd_m <- run_nj_cmd("categorical-filter", list(
  visualIdPresModel = vis_id_json,
  globalFieldName   = "[federated.1wbj86g1pwtmes15m8it21vqqp3j].[Vaccine/Metric Set]",
  membershipTarget  = "filter",
  filterUpdateType  = "filter-replace",
  filterValues      = jsonlite::toJSON(c(
    "Meeting Requirements", "Provisional", "Medical Exemption", "Religious Exemption", "Out of Compliance",
    "DTaP", "Polio", "MMR", "Hib", "HepB", "Var", "PCV", "MCV4", "Flu"
  ))
))
if (!is.null(pcd_m)) last_pcd <- pcd_m

# Keep default single Grade ('All Grades Surveyed') while iterating all academic years
# so DataTable_Table stays well under Tableau Cloud's mark limit, then pull grade breakouts.

# Iterate academic years 2017-2018 through current
cur_yr <- as.integer(format(Sys.Date(), "%Y"))
acad_years <- sprintf("%d-%d", 2017:cur_yr, 2018:(cur_yr + 1L))
all_nj_dfs <- list()

for (sy in acad_years) {
  pcd_y <- run_nj_cmd("categorical-filter", list(
    visualIdPresModel = vis_id_json,
    globalFieldName   = "[federated.1wbj86g1pwtmes15m8it21vqqp3j].[none:Year:nk]",
    membershipTarget  = "filter",
    filterUpdateType  = "filter-replace",
    filterValues      = jsonlite::toJSON(sy)
  ))
  use_pcd <- if (!is.null(pcd_y)) pcd_y else last_pcd
  if (!is.null(pcd_y)) last_pcd <- pcd_y
  tvals <- build_type_vals(cur_segs)
  df_y <- decode_nj_table(use_pcd, tvals)
  if (!is.null(df_y) && nrow(df_y) > 0 && "Year" %in% names(df_y) && any(df_y$Year == sy)) {
    all_nj_dfs[[length(all_nj_dfs) + 1L]] <- df_y %>% filter(Year == sy)
    cat("  Year", sy, "->", nrow(df_y), "rows\n")
  }
}

# Also iterate individual grades for the most recent available year if Grade Set was single-select
grades_try <- c("Pre-K / Childcare", "Kindergarten", "1st Grade", "6th Grade")
latest_sy <- if (length(all_nj_dfs) > 0) tail(unique(bind_rows(all_nj_dfs)$Year), 1) else "2024-2025"

for (sy in acad_years) {
  # Check if Kindergarten already present for sy
  existing_grades <- if (length(all_nj_dfs) > 0) unique(bind_rows(all_nj_dfs)$`Pupil Grade`[bind_rows(all_nj_dfs)$Year == sy]) else character(0)
  if (length(existing_grades) > 1) next
  if (!(sy %in% unique(bind_rows(all_nj_dfs)$Year))) next

  run_nj_cmd("categorical-filter", list(
    visualIdPresModel = vis_id_json,
    globalFieldName   = "[federated.1wbj86g1pwtmes15m8it21vqqp3j].[none:Year:nk]",
    membershipTarget  = "filter",
    filterUpdateType  = "filter-replace",
    filterValues      = jsonlite::toJSON(sy)
  ))

  for (gr in grades_try) {
    pcd_gr <- run_nj_cmd("categorical-filter", list(
      visualIdPresModel = vis_id_json,
      globalFieldName   = "[federated.1wbj86g1pwtmes15m8it21vqqp3j].[Grade Set]",
      membershipTarget  = "filter",
      filterUpdateType  = "filter-replace",
      filterValues      = jsonlite::toJSON(gr)
    ))
    if (!is.null(pcd_gr)) {
      tvals <- build_type_vals(cur_segs)
      df_gr <- decode_nj_table(pcd_gr, tvals)
      if (!is.null(df_gr) && nrow(df_gr) > 0) {
        all_nj_dfs[[length(all_nj_dfs) + 1L]] <- df_gr
      }
    }
  }
}

raw_nj <- bind_rows(all_nj_dfs) %>% distinct()
if (nrow(raw_nj) == 0) stop("Failed to extract NJ ASR/Audit table rows.")
vroom::vroom_write(raw_nj, "raw/nj_asr_audit.csv.gz", delim = ",")
cat("  Total unique NJ rows:", nrow(raw_nj), "\n")

status_map <- c(
  "Meeting Requirements" = "schoolvax_all_req_rate",
  "Provisional"          = "schoolvax_provisional_rate",
  "Medical Exemption"    = "schoolvax_total_exempt_med_rate",
  "Medical Exemptions"   = "schoolvax_total_exempt_med_rate",
  "Religious Exemption"  = "schoolvax_total_exempt_rel_rate",
  "Religious Exemptions" = "schoolvax_total_exempt_rel_rate",
  "Out of Compliance"    = "schoolvax_noncompliant_rate",
  "DTaP"                 = "schoolvax_dtap_rate",
  "Polio"                = "schoolvax_polio_rate",
  "MMR"                  = "schoolvax_mmr_rate",
  "Hib"                  = "schoolvax_hib_rate",
  "HepB"                 = "schoolvax_hepb_rate",
  "Var"                  = "schoolvax_varicella_rate",
  "PCV"                  = "schoolvax_pcv_rate",
  "MCV4"                 = "schoolvax_meningococcal_rate",
  "Flu"                  = "schoolvax_flu_rate"
)

nj_cleaned <- raw_nj %>%
  mutate(
    county_clean = toupper(str_squish(County)),
    start_yr = suppressWarnings(as.integer(substr(Year, 1, 4))),
    time = sprintf("%04d-09-01", start_yr),
    age = str_squish(`Pupil Grade`),
    enrollment = suppressWarnings(as.numeric(gsub(",", "", `AGG(Pupil Sample Size)`))),
    raw_val_str = str_squish(`AGG(Value Suppressed Label)`),
    is_suppressed = grepl("<|\\*|Suppress", raw_val_str, ignore.case = TRUE),
    val = ifelse(is_suppressed, NA_real_, round(suppressWarnings(as.numeric(gsub("[,%]", "", raw_val_str))), 2)),
    measure = status_map[str_squish(`Immunization Status`)]
  ) %>%
  left_join(nj_fips, by = "county_clean") %>%
  mutate(
    geography = ifelse(grepl("NJ OVERALL", county_clean), "34", geography)
  ) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(measure))

meta_nj <- nj_cleaned %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = max(enrollment, na.rm = TRUE),
    suppressed_flag = any(is_suppressed, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(enrollment = ifelse(is.infinite(enrollment), NA_real_, enrollment))

data_nj <- nj_cleaned %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  left_join(meta_nj, by = c("geography", "time", "age")) %>%
  relocate(geography, time, age, enrollment, suppressed_flag) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_nj, "standard/data.csv.gz", delim = ",")
cat("Saved NJ standard/data.csv.gz:", nrow(data_nj), "rows x", ncol(data_nj), "cols\n")

raw_state <- list(
  rows = nrow(raw_nj),
  hash = digest::digest(raw_nj)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("New Jersey ASR/Audit ingestion complete!\n")
