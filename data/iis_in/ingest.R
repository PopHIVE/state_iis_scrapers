# =============================================================================
# Indiana Children and Hoosier Immunization Registry Program (CHIRP) Ingestion
# Source 1: Indiana Management Performance Hub (MPH) CKAN Open Data
#   - Childhood 19-35m Quarterly Workbook (2012 Q1 - 2024 Q4):
#     https://hub.mph.in.gov/dataset/cf7d31c2-d016-4540-b5e6-dcd7703c93c9/resource/d378dc3b-ad46-462f-a773-f0d7578df8c6/download/cra_mph_data.xlsx
#   - COVID-19 County Vaccinations by Date (2020-12 - 2023-05):
#     https://hub.mph.in.gov/dataset/c484a6a3-2f32-4af9-8e02-c98801c3454f/resource/0d19c96d-01dd-40c6-9323-5af5b98b572b/download/county-vaccinations-by-date.csv
# Source 2: Indiana Department of Health (IDOH) CHIRP Tableau Server Dashboards
#   - CRAImmunizationDashboard (19-35 Months, extends workbook through 2025-2026+)
#   - HPVImmunizationDashboard (9-12 Years HPV Initiation & Up-to-Date)
#   - AdolescentImmunizationDashboard (13-18 Years Tdap, MCV, HPV, MMR, HepB, Var)
#   - AdultImmunizationDashboard (19-26, 27-49, 50-64, 65+ Routine & Flu)
#   - FluVaccinedashboard (Pediatric Influenza by County across 3 age cohorts)
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(readxl)
library(vroom)
library(stringr)
library(tibble)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Indiana FIPS lookup (State = "18", 92 counties 18001-18183)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
in_fips <- all_fips %>%
  filter(state == "IN", nchar(geography) == 5) %>%
  mutate(
    county_key = gsub("[^A-Z0-9]", "", toupper(str_remove(geography_name, "\\s+County$")))
  ) %>%
  select(geography, county_key)

httr_cfg <- httr::config(ssl_verifypeer = FALSE)
ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
in_viz_base <- "https://datavizpublic.in.gov"

# Normalize percentage strings or 0-1 proportions strictly to 0-100 percentages
norm_pct <- function(x_chr) {
  x_chr <- as.character(x_chr)
  has_pct <- grepl("%", x_chr)
  num <- suppressWarnings(as.numeric(gsub("%", "", x_chr)))
  out <- ifelse(has_pct, num, ifelse(!is.na(num) & num <= 1.0001, num * 100, num))
  round(out, 2)
}

quarter_to_date <- function(yr, qtr) {
  y <- suppressWarnings(as.integer(str_extract(as.character(yr), "[0-9]{4}")))
  q <- suppressWarnings(as.integer(str_extract(as.character(qtr), "[1-4]")))
  sfx <- c("03-31", "06-30", "09-30", "12-31")[q]
  ifelse(is.na(y) | is.na(q), NA_character_, sprintf("%04d-%s", y, sfx))
}

my_int_to_date <- function(ym_chr) {
  ym_int <- suppressWarnings(as.integer(ym_chr))
  y <- ym_int %/% 100L
  m <- ym_int %% 100L
  sfx <- ifelse(m == 3L, "03-31",
         ifelse(m == 6L, "06-30",
         ifelse(m == 9L, "09-30",
         ifelse(m == 12L, "12-31", NA_character_))))
  ifelse(is.na(y) | is.na(sfx), NA_character_, sprintf("%04d-%s", y, sfx))
}

# =============================================================================
# VizQL Session & Multi-Pane Decoder Helpers
# =============================================================================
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

decode_all_panes <- function(pcd, type_vals) {
  if (is.null(pcd) || is.null(pcd$paneColumnsList) || length(pcd$paneColumnsList) == 0) return(list())
  viz_cols <- pcd$vizDataColumns
  res <- list()
  for (pi in seq_along(pcd$paneColumnsList)) {
    pane_cols <- pcd$paneColumnsList[[pi]]$vizPaneColumns
    out <- list()
    for (vc in viz_cols) {
      cap <- vc$fieldCaption
      if (is.null(cap) || !nzchar(cap)) next
      p_idxs <- unlist(vc$paneIndices)
      c_idxs <- unlist(vc$columnIndices)
      pos <- if (length(p_idxs) > 0) match(pi - 1L, p_idxs) else if (length(c_idxs) >= pi) pi else NA_integer_
      if (is.na(pos) || pos > length(c_idxs)) next
      c_idx <- c_idxs[pos] + 1L
      if (c_idx < 1L || c_idx > length(pane_cols)) next
      pc <- pane_cols[[c_idx]]
      dt <- ifelse(is.null(vc$dataType), "cstring", vc$dataType)
      v_idxs <- unlist(pc$valueIndices)
      a_idxs <- unlist(pc$aliasIndices)
      if (length(v_idxs) > 0) {
        pool <- type_vals[[dt]]
        vals <- vapply(v_idxs, function(ix) if (ix < 0L) NA_character_ else pool[ix + 1L], character(1))
      } else if (length(a_idxs) > 0) {
        dt_pool <- type_vals[[dt]]
        cs_pool <- type_vals[["cstring"]]
        vals <- vapply(a_idxs, function(ix) if (ix < 0L) cs_pool[(-1L - ix) + 1L] else dt_pool[ix + 1L], character(1))
      } else {
        next
      }
      out[[str_squish(cap)]] <- vals
    }
    lens <- vapply(out, length, integer(1))
    if (length(lens) > 0) {
      out <- out[lens == max(lens)]
      res[[length(res) + 1L]] <- as_tibble(out)
    }
  }
  res
}

open_vizql_session <- function(wb, view) {
  h <- httr::handle(in_viz_base)
  r_start <- httr::POST(
    sprintf("%s/vizql/w/%s/v/%s/startSession/viewing?:embed=y&:isGuestRedirectFromVizportal=y&:showVizHome=no", in_viz_base, wb, view),
    body = "",
    encode = "raw",
    handle = h,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Tableau-Viz-Path" = paste0("/w/", wb, "#0")),
    httr::timeout(45)
  )
  httr::stop_for_status(r_start)
  cfg <- jsonlite::fromJSON(httr::content(r_start, as = "text", encoding = "UTF-8"))
  dash_name <- utils::URLdecode(cfg$sheetId)
  hdrs_resp <- httr::headers(r_start)
  gsh_idx <- which(tolower(names(hdrs_resp)) == "global-session-header")
  req_hdrs <- c("Accept" = "text/javascript", "X-Tsi-Active-Tab" = dash_name)
  if (length(gsh_idx) > 0 && nzchar(hdrs_resp[[gsh_idx[1]]])) {
    req_hdrs["Global-Session-Header"] <- hdrs_resp[[gsh_idx[1]]]
  }

  r_boot <- httr::POST(
    paste0(in_viz_base, cfg$vizql_root, "/bootstrapSession/sessions/", cfg$sessionid),
    body = list(sheet_id = dash_name),
    encode = "form",
    handle = h,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(.headers = req_hdrs),
    httr::timeout(60)
  )
  httr::stop_for_status(r_boot)
  chunks <- parse_vizql_chunks(httr::content(r_boot, as = "text", encoding = "UTF-8"))
  si <- chunks[[2]]$secondaryInfo$presModelMap
  cur_segs <- si$dataDictionary$presModelHolder$genDataDictionaryPresModel$dataSegments
  boot_pmap <- si$vizData$presModelHolder$genPresModelMapPresModel$presModelMap

  pcds <- list()
  for (wsn in names(boot_pmap)) {
    pcds[[wsn]] <- boot_pmap[[wsn]]$presModelHolder$genVizDataPresModel$paneColumnsData
  }
  qfs <- list()
  dpm <- chunks[[1]]$worldUpdate$applicationPresModel$workbookPresModel$dashboardPresModel
  if (!is.null(dpm$zones)) {
    for (zv in dpm$zones) {
      if (isTRUE(grepl("phone", zv$worksheet, ignore.case = TRUE))) next
      qf <- zv$presModelHolder$quickFilterDisplay$quickFilter
      if (!is.null(qf) && !is.null(qf$fn)) qfs[[qf$fn]] <- qf$selectionSummary
    }
  }

  list(h = h, cfg = cfg, dn = dash_name, rh = req_hdrs, segs = cur_segs, pcds = pcds, qfs = qfs)
}

apply_filter_idx <- function(sess, ws, fn, idx, is_dash = TRUE) {
  vis <- if (is_dash) list(worksheet = ws, dashboard = sess$dn) else list(worksheet = ws, dashboard = "")
  r_cmd <- httr::POST(
    paste0(in_viz_base, sess$cfg$vizql_root, "/sessions/", sess$cfg$sessionid, "/commands/tabdoc/categorical-filter-by-index"),
    body = list(
      visualIdPresModel = jsonlite::toJSON(vis, auto_unbox = TRUE),
      globalFieldName = fn,
      membershipTarget = "filter",
      filterUpdateType = "filter-replace",
      filterIndices = jsonlite::toJSON(as.integer(idx))
    ),
    encode = "form",
    handle = sess$h,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(.headers = sess$rh),
    httr::timeout(45)
  )
  httr::stop_for_status(r_cmd)
  co <- jsonlite::fromJSON(httr::content(r_cmd, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  apm <- co$vqlCmdResponse$layoutStatus$applicationPresModel
  ns <- apm$dataDictionary$dataSegments
  if (!is.null(ns)) {
    for (sk in names(ns)) sess$segs[[sk]] <- ns[[sk]]
  }
  zones <- apm$workbookPresModel$dashboardPresModel$zones
  if (!is.null(zones)) {
    for (zv in zones) {
      if (!is.null(zv$worksheet) && !is.null(zv$presModelHolder$visual$vizData$paneColumnsData)) {
        sess$pcds[[zv$worksheet]] <- zv$presModelHolder$visual$vizData$paneColumnsData
      }
      if (!isTRUE(grepl("phone", zv$worksheet, ignore.case = TRUE))) {
        qf <- zv$presModelHolder$quickFilterDisplay$quickFilter
        if (!is.null(qf) && !is.null(qf$fn)) {
          sess$qfs[[qf$fn]] <- qf$selectionSummary
        }
      }
    }
  } else {
    # Single-worksheet view (e.g. FluVaccinedashboard/Map)
    find_pcd <- function(x) {
      if (!is.list(x)) return(NULL)
      if (!is.null(x$paneColumnsData)) return(x$paneColumnsData)
      for (el in x) {
        r <- find_pcd(el)
        if (!is.null(r)) return(r)
      }
      NULL
    }
    pcd_ws <- find_pcd(apm)
    if (!is.null(pcd_ws)) sess$pcds[[ws]] <- pcd_ws
  }
  sess
}

discover_domain <- function(sess, ws, fn, max_n = 25L) {
  # Nudge to index 1 first so index 0 is never a no-op delta
  sess <- apply_filter_idx(sess, ws, fn, 1L, is_dash = TRUE)
  vals <- character(0)
  for (idx in 0:(max_n - 1L)) {
    sess <- apply_filter_idx(sess, ws, fn, idx, is_dash = TRUE)
    sel <- sess$qfs[[fn]]
    if (is.null(sel) || is.na(sel) || sel == "(None)") break
    vals <- c(vals, sel)
  }
  if (length(vals) > 0) sess <- apply_filter_idx(sess, ws, fn, 0L, is_dash = TRUE)
  list(sess = sess, vals = vals)
}

map_cra_measure <- function(m) {
  ml <- toupper(str_squish(m))
  case_when(
    grepl("SERIES", ml)                     ~ "iis_7series",
    grepl("DTAP", ml)                       ~ "iis_dtap",
    grepl("POLIO|IPV", ml)                  ~ "iis_polio",
    grepl("MMR|MEASLES", ml)                ~ "iis_mmr",
    grepl("HIB|HAEMOPH", ml)                ~ "iis_hib",
    grepl("HEPATITIS B|HEP B|^HEPB$", ml)   ~ "iis_hepb",
    grepl("VAR", ml)                        ~ "iis_varicella",
    grepl("PCV|PNEUMO", ml)                 ~ "iis_pcv",
    TRUE                                    ~ NA_character_
  )
}

map_adol_measure <- function(m) {
  ml <- toupper(str_squish(m))
  case_when(
    grepl("TDAP|TETANUS", ml)               ~ "iis_tdap_rate",
    grepl("MCV|MENING", ml)                 ~ "iis_meningococcal_rate",
    grepl("HPV|PAPILLO", ml)                ~ "iis_hpv_rate",
    grepl("MMR|MEASLES", ml)                ~ "iis_mmr_rate",
    grepl("HEPATITIS B|HEP B|^HEPB$", ml)   ~ "iis_hepb_rate",
    grepl("VAR", ml)                        ~ "iis_varicella_rate",
    TRUE                                    ~ NA_character_
  )
}

map_adult_measure <- function(m) {
  ml <- toupper(str_squish(m))
  case_when(
    grepl("TDAP|TETANUS", ml)               ~ "iis_tdap_rate",
    grepl("HPV|PAPILLO", ml)                ~ "iis_hpv_rate",
    grepl("HEPATITIS A|HEP A|^HEPA$", ml)   ~ "iis_hepa_rate",
    grepl("HEPATITIS B|HEP B|^HEPB$", ml)   ~ "iis_hepb_rate",
    grepl("SHINGLES|SHI|ZOSTER", ml)        ~ "iis_zoster_rate",
    grepl("PCV|PNEUMO", ml)                 ~ "iis_pneumococcal_rate",
    grepl("FLU|INFLUENZA", ml)              ~ "iis_flu_rate",
    TRUE                                    ~ NA_character_
  )
}

norm_adult_age <- function(a) {
  al <- str_squish(as.character(a))
  case_when(
    grepl("^19", al) ~ "19-26 Years",
    grepl("^27", al) ~ "27-49 Years",
    grepl("^50", al) ~ "50-64 Years",
    grepl("^65", al) ~ "65+ Years",
    TRUE             ~ al
  )
}

# =============================================================================
# PART 1: MPH CKAN Historical + Quarterly 19-35 Months Workbook (2012-2024)
# =============================================================================
cat("Downloading MPH CKAN 19-35m CHIRP workbook (cra_mph_data.xlsx)...\n")
cra_xlsx_url <- "https://hub.mph.in.gov/dataset/cf7d31c2-d016-4540-b5e6-dcd7703c93c9/resource/d378dc3b-ad46-462f-a773-f0d7578df8c6/download/cra_mph_data.xlsx"
cra_xlsx_path <- "raw/cra_mph_data.xlsx"
r_xlsx <- httr::GET(cra_xlsx_url, httr::write_disk(cra_xlsx_path, overwrite = TRUE), httr_cfg, httr::user_agent(ua_str), httr::timeout(90))
httr::stop_for_status(r_xlsx)

raw_cra_xlsx <- readxl::read_excel(cra_xlsx_path)
cat("  cra_mph_data.xlsx rows:", nrow(raw_cra_xlsx), "\n")

cra_clean <- raw_cra_xlsx %>%
  mutate(
    geography = sprintf("%05d", as.integer(COUNTY_CODE)),
    time = as.character(as.Date(as.character(QUARTER_END_DATE), format = "%m/%d/%Y")),
    age = "19-35 Months",
    m_base = map_cra_measure(MEASURE),
    cp = suppressWarnings(as.numeric(COUNT_PATIENTS)),
    cv_raw = suppressWarnings(as.numeric(COUNT_VACCINATED)),
    r_raw = norm_pct(RATE),
    # Guard against data-entry errors where COUNT_VACCINATED > COUNT_PATIENTS (e.g. Pike 2017 Q1 PCV)
    valid_vax = !is.na(cv_raw) & !is.na(cp) & cp > 0 & cv_raw <= cp,
    cv = ifelse(valid_vax, cv_raw, NA_real_),
    rate_val = ifelse(valid_vax, ifelse(!is.na(r_raw) & r_raw <= 100, r_raw, round(cv_raw / cp * 100, 2)), NA_real_)
  ) %>%
  filter(geography %in% in_fips$geography, !is.na(time), !is.na(m_base))

# County-level wide 19-35m from workbook
cra_co_pop <- cra_clean %>%
  group_by(geography, time, age) %>%
  summarise(iis_pop = first(na.omit(cp)), .groups = "drop")

cra_co_long <- bind_rows(
  cra_clean %>% transmute(geography, time, age, measure = paste0(m_base, "_count"), val = cv),
  cra_clean %>% transmute(geography, time, age, measure = paste0(m_base, "_rate"), val = rate_val)
)

# Population-weighted Statewide ("18") 19-35m from workbook
cra_st_pop <- cra_co_pop %>%
  group_by(time, age) %>%
  summarise(geography = "18", iis_pop = sum(iis_pop, na.rm = TRUE), .groups = "drop")

cra_st_agg <- cra_clean %>%
  filter(valid_vax) %>%
  group_by(time, age, m_base) %>%
  summarise(
    sum_cv = sum(cv, na.rm = TRUE),
    sum_cp = sum(cp, na.rm = TRUE),
    rate_st = round(sum_cv / sum_cp * 100, 2),
    .groups = "drop"
  )

cra_st_long <- bind_rows(
  cra_st_agg %>% transmute(geography = "18", time, age, measure = paste0(m_base, "_count"), val = sum_cv),
  cra_st_agg %>% transmute(geography = "18", time, age, measure = paste0(m_base, "_rate"), val = rate_st)
)

cra_pop_all <- bind_rows(cra_co_pop, cra_st_pop)
max_cra_xlsx_date <- max(as.Date(cra_clean$time), na.rm = TRUE)
cat("  Workbook max date:", as.character(max_cra_xlsx_date), "\n")

# =============================================================================
# PART 2: 4 Live Quarterly IDOH CHIRP Tableau Dashboards (2023 - 2026+)
# =============================================================================
tableau_raw_records <- list()

# --- 2A. CRAImmunizationDashboard (19-35 Months for quarters > max_cra_xlsx_date) ---
cat("Fetching IDOH CRAImmunizationDashboard (19-35 Months post-workbook quarters)...\n")
s_cra <- open_vizql_session("CRAImmunizationDashboard", "VaccinationRates")
cra_yr_fn <- "[federated.1x5p2a21afsnno1dn5e090xod30b].[none:YEAR:ok]"
cra_q_fn  <- "[federated.1x5p2a21afsnno1dn5e090xod30b].[none:QUARTER:nk]"
cra_m_fn  <- "[federated.1x5p2a21afsnno1dn5e090xod30b].[none:MEASURE:nk]"

d_m <- discover_domain(s_cra, "Map", cra_m_fn); s_cra <- d_m$sess; cra_measures <- d_m$vals
d_y <- discover_domain(s_cra, "Map", cra_yr_fn); s_cra <- d_y$sess; cra_years <- d_y$vals

for (yi in seq_along(cra_years) - 1L) {
  yr_lbl <- cra_years[yi + 1L]
  if (suppressWarnings(as.integer(yr_lbl)) < as.integer(format(max_cra_xlsx_date, "%Y"))) next
  s_cra <- apply_filter_idx(s_cra, "Map", cra_yr_fn, yi)
  for (qi in 0:3) {
    s_cra <- apply_filter_idx(s_cra, "STATE", cra_q_fn, qi)
    q_lbl <- s_cra$qfs[[cra_q_fn]]
    if (is.null(q_lbl) || is.na(q_lbl) || q_lbl == "(None)") break
    t_str <- quarter_to_date(yr_lbl, q_lbl)
    if (is.na(t_str) || as.Date(t_str) <= max_cra_xlsx_date) next

    tv <- build_type_vals(s_cra$segs)
    st_panes <- decode_all_panes(s_cra$pcds[["STATE"]], tv)
    if (length(st_panes) > 0) {
      st_df <- st_panes[[1]]
      tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
        dashboard = "CRA", geography = "18", county = "STATEWIDE", time = t_str,
        age = "19-35 Months", measure_raw = st_df$Measure, val = norm_pct(st_df$`SUM(State Rates)`)
      )
    }

    for (mi in seq_along(cra_measures) - 1L) {
      s_cra <- apply_filter_idx(s_cra, "Map", cra_m_fn, mi)
      tv_m <- build_type_vals(s_cra$segs)
      mp_panes <- decode_all_panes(s_cra$pcds[["Map"]], tv_m)
      if (length(mp_panes) > 0) {
        mp_df <- mp_panes[[1]]
        ckey <- gsub("[^A-Z0-9]", "", toupper(mp_df$County))
        geos <- in_fips$geography[match(ckey, in_fips$county_key)]
        tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
          dashboard = "CRA", geography = geos, county = mp_df$County, time = t_str,
          age = "19-35 Months", measure_raw = cra_measures[mi + 1L], val = norm_pct(mp_df$`SUM(Rate)`)
        )
      }
    }
  }
}

# --- 2B. HPVImmunizationDashboard (9-12 Years: Initiation & Up-to-Date) ---
cat("Fetching IDOH HPVImmunizationDashboard (9-12 Years)...\n")
# Statewide multi-quarter series from TrendAnalysis
s_hpvt <- open_vizql_session("HPVImmunizationDashboard", "TrendAnalysis")
tv_hpvt <- build_type_vals(s_hpvt$segs)
ini_st_panes <- decode_all_panes(s_hpvt$pcds[["Trend ini State"]], tv_hpvt)
if (length(ini_st_panes) > 0) {
  df_ini <- ini_st_panes[[1]]
  tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
    dashboard = "HPV", geography = "18", county = "STATEWIDE",
    time = my_int_to_date(df_ini$`MY(Quarter End Date)`),
    age = "9-12 Years", measure_raw = "HPV Initiation", val = norm_pct(df_ini$`SUM(State Rates)`)
  )
}
utd_st_panes <- decode_all_panes(s_hpvt$pcds[["Trend UTD State"]], tv_hpvt)
if (length(utd_st_panes) > 0) {
  df_utd <- utd_st_panes[[1]]
  tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
    dashboard = "HPV", geography = "18", county = "STATEWIDE",
    time = my_int_to_date(df_utd$`MY(Quarter End Date)`),
    age = "9-12 Years", measure_raw = "HPV Up-to-Date", val = norm_pct(df_utd$`SUM(State Rate )`)
  )
}

# County (and BAR_STATE fallback) across all quarters from VaccinationRates
s_hpv <- open_vizql_session("HPVImmunizationDashboard", "VaccinationRates")
hpv_yr_fn <- "[federated.0wa1hyp02nlt6t16owbug0rlupy6].[none:YEAR:ok]"
hpv_q_fn  <- "[federated.0wa1hyp02nlt6t16owbug0rlupy6].[none:QUARTER:nk]"
hpv_m_fn  <- "[federated.0wa1hyp02nlt6t16owbug0rlupy6].[none:DOSE_NUMBER:nk]"

d_hm <- discover_domain(s_hpv, "Q2-1 MAP", hpv_m_fn); s_hpv <- d_hm$sess; hpv_measures <- d_hm$vals
d_hy <- discover_domain(s_hpv, "Q2-1 MAP", hpv_yr_fn); s_hpv <- d_hy$sess; hpv_years <- d_hy$vals

for (yi in seq_along(hpv_years) - 1L) {
  yr_lbl <- hpv_years[yi + 1L]
  s_hpv <- apply_filter_idx(s_hpv, "Q2-1 MAP", hpv_yr_fn, yi)
  for (qi in 0:3) {
    s_hpv <- apply_filter_idx(s_hpv, "Q2-1 BAR_STATE ", hpv_q_fn, qi)
    q_lbl <- s_hpv$qfs[[hpv_q_fn]]
    if (is.null(q_lbl) || is.na(q_lbl) || q_lbl == "(None)") break
    t_str <- quarter_to_date(yr_lbl, q_lbl)
    if (is.na(t_str)) next

    # Also capture BAR_STATE panes (covers 2026 Q3 UTD state rate if omitted on Trend UTD State)
    tv_b <- build_type_vals(s_hpv$segs)
    bar_panes <- decode_all_panes(s_hpv$pcds[["Q2-1 BAR_STATE "]], tv_b)
    for (bp in bar_panes) {
      dn_val <- as.character(bp$`Dose Number`[1])
      r_col <- intersect(c("SUM(State Rates)", "SUM(State Rate )"), colnames(bp))
      r_vals <- unlist(lapply(r_col, function(cn) norm_pct(bp[[cn]][1])))
      r_val <- first(na.omit(r_vals))
      if (!is.na(r_val)) {
        tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
          dashboard = "HPV", geography = "18", county = "STATEWIDE", time = t_str,
          age = "9-12 Years", measure_raw = ifelse(dn_val == "1", "HPV Initiation", "HPV Up-to-Date"),
          val = r_val
        )
      }
    }

    for (mi in seq_along(hpv_measures) - 1L) {
      s_hpv <- apply_filter_idx(s_hpv, "Q2-1 MAP", hpv_m_fn, mi)
      tv_m <- build_type_vals(s_hpv$segs)
      mp_panes <- decode_all_panes(s_hpv$pcds[["Q2-1 MAP"]], tv_m)
      if (length(mp_panes) > 0) {
        mp_df <- mp_panes[[1]]
        ckey <- gsub("[^A-Z0-9]", "", toupper(mp_df$County))
        geos <- in_fips$geography[match(ckey, in_fips$county_key)]
        tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
          dashboard = "HPV", geography = geos, county = mp_df$County, time = t_str,
          age = "9-12 Years", measure_raw = hpv_measures[mi + 1L], val = norm_pct(mp_df$`SUM(County Rates)`)
        )
      }
    }
  }
}

# --- 2C. AdolescentImmunizationDashboard (13-18 Years) ---
cat("Fetching IDOH AdolescentImmunizationDashboard (13-18 Years)...\n")
s_adol <- open_vizql_session("AdolescentImmunizationDashboard", "VaccinationRates")
adol_yr_fn <- "[federated.1lhcbhw0nrygr71ggi6dz1coftjl].[none:YEAR:ok]"
adol_q_fn  <- "[federated.1lhcbhw0nrygr71ggi6dz1coftjl].[none:QUARTER:nk]"
adol_m_fn  <- "[federated.1lhcbhw0nrygr71ggi6dz1coftjl].[none:MEASURE:nk]"

d_am <- discover_domain(s_adol, "Map", adol_m_fn); s_adol <- d_am$sess; adol_measures <- d_am$vals
d_ay <- discover_domain(s_adol, "Map", adol_yr_fn); s_adol <- d_ay$sess; adol_years <- d_ay$vals

for (yi in seq_along(adol_years) - 1L) {
  yr_lbl <- adol_years[yi + 1L]
  s_adol <- apply_filter_idx(s_adol, "Map", adol_yr_fn, yi)
  for (qi in 0:3) {
    s_adol <- apply_filter_idx(s_adol, "Map", adol_q_fn, qi)
    q_lbl <- s_adol$qfs[[adol_q_fn]]
    if (is.null(q_lbl) || is.na(q_lbl) || q_lbl == "(None)") break
    t_str <- quarter_to_date(yr_lbl, q_lbl)
    if (is.na(t_str)) next

    tv <- build_type_vals(s_adol$segs)
    st_panes <- decode_all_panes(s_adol$pcds[["State View"]], tv)
    if (length(st_panes) > 0) {
      st_df <- st_panes[[1]]
      tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
        dashboard = "Adolescent", geography = "18", county = "STATEWIDE", time = t_str,
        age = "13-18 Years", measure_raw = st_df$Measure, val = norm_pct(st_df$`SUM(Indiana State Rates)`)
      )
    }

    for (mi in seq_along(adol_measures) - 1L) {
      s_adol <- apply_filter_idx(s_adol, "Map", adol_m_fn, mi)
      tv_m <- build_type_vals(s_adol$segs)
      mp_panes <- decode_all_panes(s_adol$pcds[["Map"]], tv_m)
      if (length(mp_panes) > 0) {
        mp_df <- mp_panes[[1]]
        ckey <- gsub("[^A-Z0-9]", "", toupper(mp_df$County))
        geos <- in_fips$geography[match(ckey, in_fips$county_key)]
        tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
          dashboard = "Adolescent", geography = geos, county = mp_df$County, time = t_str,
          age = "13-18 Years", measure_raw = adol_measures[mi + 1L], val = norm_pct(mp_df$`SUM(County Rates)`)
        )
      }
    }
  }
}

# --- 2D. AdultImmunizationDashboard (19-26, 27-49, 50-64, 65+ Years) ---
cat("Fetching IDOH AdultImmunizationDashboard (Adult Age Cohorts)...\n")
s_adlt <- open_vizql_session("AdultImmunizationDashboard", "VaccinationRates")
adlt_ag_fn <- "[federated.1nt8ty60m38v5i16jpond0v9m9v2].[none:AGE_GROUP:nk]"
adlt_yr_fn <- "[federated.1nt8ty60m38v5i16jpond0v9m9v2].[none:YEAR:ok]"
adlt_q_fn  <- "[federated.1nt8ty60m38v5i16jpond0v9m9v2].[none:QUARTER:nk]"
adlt_m_fn  <- "[federated.1nt8ty60m38v5i16jpond0v9m9v2].[none:MEASURE:nk]"

d_ag <- discover_domain(s_adlt, "Map", adlt_ag_fn); s_adlt <- d_ag$sess; adlt_ages <- d_ag$vals
d_um <- discover_domain(s_adlt, "Map", adlt_m_fn);  s_adlt <- d_um$sess; adlt_measures <- d_um$vals
d_uy <- discover_domain(s_adlt, "Map", adlt_yr_fn); s_adlt <- d_uy$sess; adlt_years <- d_uy$vals

adlt_m_std <- map_adult_measure(adlt_measures)

for (yi in seq_along(adlt_years) - 1L) {
  yr_lbl <- adlt_years[yi + 1L]
  # Open a clean session per year to prevent VizQL segment accumulation bloat
  s_adlt_y <- open_vizql_session("AdultImmunizationDashboard", "VaccinationRates")
  s_adlt_y <- apply_filter_idx(s_adlt_y, "Map", adlt_yr_fn, yi)
  for (qi in 0:3) {
    s_adlt_y <- apply_filter_idx(s_adlt_y, "Map", adlt_q_fn, qi)
    q_lbl <- s_adlt_y$qfs[[adlt_q_fn]]
    if (is.null(q_lbl) || is.na(q_lbl) || q_lbl == "(None)") break
    t_str <- quarter_to_date(yr_lbl, q_lbl)
    if (is.na(t_str)) next

    for (ai in seq_along(adlt_ages) - 1L) {
      ag_std <- norm_adult_age(adlt_ages[ai + 1L])
      s_adlt_y <- apply_filter_idx(s_adlt_y, "Map", adlt_ag_fn, ai)
      tv_s <- build_type_vals(s_adlt_y$segs)
      st_panes <- decode_all_panes(s_adlt_y$pcds[["State View"]], tv_s)

      active_std <- adlt_m_std
      if (length(st_panes) > 0) {
        st_df <- st_panes[[1]] %>%
          mutate(
            m_std = map_adult_measure(Measure),
            val_pct = norm_pct(`AVG(State Rates )`)
          ) %>%
          filter(!is.na(m_std), !is.na(val_pct))

        active_std <- unique(st_df$m_std)
        if (nrow(st_df) > 0) {
          tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
            dashboard = "Adult", geography = "18", county = "STATEWIDE", time = t_str,
            age = ag_std, measure_raw = st_df$Measure, val = st_df$val_pct
          )
        }
      }

      active_mis <- which(adlt_m_std %in% active_std) - 1L
      for (mi in active_mis) {
        s_adlt_y <- apply_filter_idx(s_adlt_y, "Map", adlt_m_fn, mi)
        tv_m <- build_type_vals(s_adlt_y$segs)
        mp_panes <- decode_all_panes(s_adlt_y$pcds[["Map"]], tv_m)
        if (length(mp_panes) > 0) {
          mp_df <- mp_panes[[1]]
          ckey <- gsub("[^A-Z0-9]", "", toupper(mp_df$County))
          geos <- in_fips$geography[match(ckey, in_fips$county_key)]
          tableau_raw_records[[length(tableau_raw_records) + 1L]] <- tibble(
            dashboard = "Adult", geography = geos, county = mp_df$County, time = t_str,
            age = ag_std, measure_raw = adlt_measures[mi + 1L], val = norm_pct(mp_df$`SUM(County Rates )`)
          )
        }
      }
    }
  }
}

raw_tableau <- bind_rows(tableau_raw_records) %>%
  filter(!is.na(geography), !is.na(time), !is.na(val))
vroom::vroom_write(raw_tableau, "raw/in_chirp_tableau_dashboards.csv.gz", delim = ",")
cat("  Saved raw/in_chirp_tableau_dashboards.csv.gz:", nrow(raw_tableau), "rows\n")

# Map Tableau records to standardized measure names (separating Adult Flu for respiratory)
tableau_mapped <- raw_tableau %>%
  mutate(
    measure = case_when(
      dashboard == "CRA" ~ paste0(map_cra_measure(measure_raw), "_rate"),
      dashboard == "HPV" & grepl("Initiation", measure_raw, ignore.case = TRUE) ~ "iis_hpv_1dose_rate",
      dashboard == "HPV" ~ "iis_hpv_rate",
      dashboard == "Adolescent" ~ map_adol_measure(measure_raw),
      dashboard == "Adult" ~ map_adult_measure(measure_raw),
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(measure), measure != "NA_rate")

# Assemble standard/data_routine.csv.gz
routine_long <- bind_rows(
  cra_co_long,
  cra_st_long,
  tableau_mapped %>%
    filter(measure != "iis_flu_rate") %>%
    select(geography, time, age, measure, val)
) %>%
  filter(!is.na(val))

data_routine <- routine_long %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  left_join(cra_pop_all, by = c("geography", "time", "age")) %>%
  relocate(geography, time, age, iis_pop) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 3: Respiratory CHIRP Coverage (Pediatric Flu + Adult Flu + MPH COVID-19)
# =============================================================================
cat("Fetching IDOH Children's Influenza Coverage by County (FluVaccinedashboard)...\n")
s_flu <- open_vizql_session("FluVaccinedashboard", "Map")
flu_ag_fn <- "[federated.08gh4zq1xgfh951f51x9b01f37ox].[none:AGE:nk]"

flu_ped_list <- list()
seen_flu_ages <- character(0)
for (idx in 0:5) {
  s_flu <- apply_filter_idx(s_flu, "Map", flu_ag_fn, idx, is_dash = FALSE)
  tv_f <- build_type_vals(s_flu$segs)
  f_panes <- decode_all_panes(s_flu$pcds[["Map"]], tv_f)
  if (length(f_panes) == 0) break
  df_f <- f_panes[[1]]
  ag_raw <- df_f$`ATTR(AGE GROUP)`[1]
  if (is.null(ag_raw) || is.na(ag_raw) || ag_raw %in% seen_flu_ages) break
  seen_flu_ages <- c(seen_flu_ages, ag_raw)

  # Also fetch full-precision CSV for this exact age string if available
  csv_url <- paste0(
    in_viz_base, "/views/FluVaccinedashboard/Map.csv?AGE=",
    utils::URLencode(ag_raw, reserved = TRUE), "&:embed=y&:showVizHome=no"
  )
  r_fc <- tryCatch(httr::GET(csv_url, httr_cfg, httr::user_agent(ua_str), httr::timeout(30)), error = function(e) NULL)
  used_csv <- FALSE
  if (!is.null(r_fc) && httr::status_code(r_fc) == 200) {
    txt_fc <- httr::content(r_fc, as = "text", encoding = "UTF-8")
    if (nchar(txt_fc) > 100) {
      df_fc <- vroom::vroom(I(txt_fc), show_col_types = FALSE)
      if (nrow(df_fc) >= 90 && "COUNTY" %in% colnames(df_fc)) {
        flu_ped_list[[length(flu_ped_list) + 1L]] <- df_fc %>%
          transmute(
            county = as.character(COUNTY),
            age_raw = as.character(`AGE GROUP`),
            rate = norm_pct(`Measure Values`)
          )
        used_csv <- TRUE
      }
    }
  }
  if (!used_csv) {
    flu_ped_list[[length(flu_ped_list) + 1L]] <- df_f %>%
      transmute(
        county = as.character(COUNTY),
        age_raw = as.character(`ATTR(AGE GROUP)`),
        rate = norm_pct(`Measure Values`)
      )
  }
}

raw_flu_ped <- bind_rows(flu_ped_list)
vroom::vroom_write(raw_flu_ped, "raw/in_flu_pediatric.csv.gz", delim = ",")
cat("  Pediatric Flu rows:", nrow(raw_flu_ped), "across cohorts:", paste(unique(str_squish(raw_flu_ped$age_raw)), collapse = " | "), "\n")

flu_ped_std <- raw_flu_ped %>%
  mutate(
    ckey = gsub("[^A-Z0-9]", "", toupper(county)),
    geography = in_fips$geography[match(ckey, in_fips$county_key)],
    time = "2024-05-31",
    age = str_squish(age_raw),
    iis_flu_rate = rate
  ) %>%
  filter(!is.na(geography), !is.na(iis_flu_rate)) %>%
  select(geography, time, age, iis_flu_rate)

flu_adult_std <- tableau_mapped %>%
  filter(measure == "iis_flu_rate") %>%
  group_by(geography, time, age) %>%
  summarise(iis_flu_rate = first(na.omit(val)), .groups = "drop")

cat("Downloading MPH CKAN COVID-19 County Vaccinations by Date...\n")
cov_url <- "https://hub.mph.in.gov/dataset/c484a6a3-2f32-4af9-8e02-c98801c3454f/resource/0d19c96d-01dd-40c6-9323-5af5b98b572b/download/county-vaccinations-by-date.csv"
tmp_cov <- tempfile(fileext = ".csv")
on.exit(unlink(tmp_cov), add = TRUE)
r_cov <- httr::GET(cov_url, httr::write_disk(tmp_cov, overwrite = TRUE), httr_cfg, httr::user_agent(ua_str), httr::timeout(120))
httr::stop_for_status(r_cov)

raw_covid_in <- vroom::vroom(tmp_cov, show_col_types = FALSE)
unlink(tmp_cov)
vroom::vroom_write(raw_covid_in, "raw/in_covid_county_daily.csv.gz", delim = ",")
cat("  COVID-19 daily rows:", nrow(raw_covid_in), "\n")

# Month-end date lookup for each YYYY-MM present in dataset
cov_clean <- raw_covid_in %>%
  mutate(
    dt = as.Date(date),
    ym = format(dt, "%Y-%m"),
    fips_chr = str_squish(as.character(fips))
  ) %>%
  filter(!is.na(dt), fips_chr != "Out of State")

ym_dates <- cov_clean %>%
  distinct(ym) %>%
  arrange(ym) %>%
  mutate(
    y = as.integer(substr(ym, 1, 4)),
    m = as.integer(substr(ym, 6, 7)),
    next_m = as.Date(ifelse(m == 12L, sprintf("%04d-01-01", y + 1L), sprintf("%04d-%02d-01", y, m + 1L))),
    month_end = next_m - 1L,
    max_obs = max(cov_clean$dt),
    time = as.character(pmin(month_end, max_obs))
  ) %>%
  select(ym, time)

# County monthly totals -> complete grid across all 92 counties x all months -> cumulative month-end snapshots
cov_co_monthly <- cov_clean %>%
  filter(fips_chr %in% in_fips$geography) %>%
  group_by(geography = fips_chr, ym) %>%
  summarise(
    m_doses = sum(all_doses_administered, na.rm = TRUE),
    m_1dose = sum(single_dose_administered, na.rm = TRUE),
    m_full  = sum(fully_vaccinated, na.rm = TRUE),
    m_bst1  = sum(booster_dose_administered, na.rm = TRUE),
    m_bst2  = sum(second_booster_dose_administered, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::complete(
    geography = in_fips$geography,
    ym = ym_dates$ym,
    fill = list(m_doses = 0, m_1dose = 0, m_full = 0, m_bst1 = 0, m_bst2 = 0)
  ) %>%
  arrange(geography, ym) %>%
  group_by(geography) %>%
  mutate(
    iis_covid_doses_count = cumsum(m_doses),
    iis_covid_1dose_count = cumsum(m_1dose),
    iis_covid_count = cumsum(m_full),
    iis_covid_booster_count = cumsum(m_bst1),
    iis_covid_booster2_count = cumsum(m_bst2)
  ) %>%
  ungroup()

# Statewide ("18") monthly totals (includes Indiana residents with Unknown county, excludes Out of State)
cov_st_monthly <- cov_clean %>%
  group_by(ym) %>%
  summarise(
    m_doses = sum(all_doses_administered, na.rm = TRUE),
    m_1dose = sum(single_dose_administered, na.rm = TRUE),
    m_full  = sum(fully_vaccinated, na.rm = TRUE),
    m_bst1  = sum(booster_dose_administered, na.rm = TRUE),
    m_bst2  = sum(second_booster_dose_administered, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::complete(
    ym = ym_dates$ym,
    fill = list(m_doses = 0, m_1dose = 0, m_full = 0, m_bst1 = 0, m_bst2 = 0)
  ) %>%
  arrange(ym) %>%
  mutate(
    geography = "18",
    iis_covid_doses_count = cumsum(m_doses),
    iis_covid_1dose_count = cumsum(m_1dose),
    iis_covid_count = cumsum(m_full),
    iis_covid_booster_count = cumsum(m_bst1),
    iis_covid_booster2_count = cumsum(m_bst2)
  )

cov_std <- bind_rows(cov_co_monthly, cov_st_monthly) %>%
  left_join(ym_dates, by = "ym") %>%
  mutate(age = "All") %>%
  select(
    geography,
    time,
    age,
    iis_covid_doses_count,
    iis_covid_1dose_count,
    iis_covid_count,
    iis_covid_booster_count,
    iis_covid_booster2_count
  )

data_respiratory <- bind_rows(flu_ped_std, flu_adult_std, cov_std) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  cra_xlsx_rows = nrow(raw_cra_xlsx),
  cra_xlsx_md5 = unname(tools::md5sum(cra_xlsx_path)),
  tableau_rows = nrow(raw_tableau),
  tableau_hash = digest::digest(raw_tableau),
  flu_ped_rows = nrow(raw_flu_ped),
  flu_ped_hash = digest::digest(raw_flu_ped),
  covid_rows = nrow(raw_covid_in),
  covid_hash = digest::digest(raw_covid_in)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Indiana CHIRP ingestion complete!\n")
