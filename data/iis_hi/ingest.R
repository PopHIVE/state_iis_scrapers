# =============================================================================
# Hawaii Immunization Registry (HIR / HiSIS) COVID-19 Data Ingestion
# Source: Hawaii State Department of Health (HDOH), Disease Outbreak Control
#   Division — Hawaii COVID-19 Vaccination Summary (Tableau Public)
#   https://public.tableau.com/views/HawaiiCOVID-19VaccinationSummary/SUMMARY
# Coverage:
#   1. Statewide ("15") weekly doses administered (2020-11-29 to 2025-06-08)
#   2. Statewide ("15") 9 age cohorts (6mo-4 through 75+) + All Ages (2025-06-11)
#   3. All 4 reporting Hawaii counties (15001, 15003, 15007, 15009) via VizQL
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(readr)
library(vroom)
library(stringr)
library(tibble)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

if (!file.exists("standard/datapackage.json")) {
  dcf::dcf_datapackage_init("iis_hi", dir = "standard", quiet = TRUE)
}

process <- dcf::dcf_process_record()

# Load Hawaii FIPS lookup (State = "15", reporting counties)
all_fips <- vroom::vroom(
  "../../resources/all_fips.csv.gz",
  show_col_types = FALSE,
  col_types = list(geography = "c")
)
hi_fips <- all_fips %>%
  filter(state == "HI", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_csv_text <- function(url) {
  resp <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(resp)
  httr::content(resp, as = "text", encoding = "UTF-8")
}

parse_num <- function(x) {
  suppressWarnings(as.numeric(gsub("[%,]", "", as.character(x))))
}

parse_pct_100 <- function(x, cap100 = TRUE) {
  s <- as.character(x)
  has_pct <- grepl("%", s, fixed = TRUE)
  v <- suppressWarnings(as.numeric(gsub("[%,]", "", s)))
  v <- ifelse(!is.na(v) & !has_pct & v <= 1.5, v * 100, v)
  if (cap100) v <- pmin(v, 100)
  round(v, 2)
}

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
        if (is.null(x)) NA_character_ else as.character(x)
      })))
      type_vals[[dt]] <- c(type_vals[[dt]], vals)
    }
  }
  type_vals
}

decode_pane_columns <- function(pcd, type_vals) {
  if (is.null(pcd) || length(pcd$paneColumnsList) == 0) return(NULL)
  viz_cols <- pcd$vizDataColumns
  pane_cols <- pcd$paneColumnsList[[1]]$vizPaneColumns
  out <- list()
  for (vc in viz_cols) {
    cap <- vc$fieldCaption
    if (is.null(cap) || !nzchar(cap)) next
    if (length(vc$columnIndices) == 0) next
    c_idx <- vc$columnIndices[[1]] + 1L
    if (c_idx > length(pane_cols)) next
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
  as_tibble(out[lens == target_n], .name_repair = "unique")
}

# =============================================================================
# 1. Fetch DATE.csv, SUMMARY.csv, and AGE.csv from Tableau Public
# =============================================================================
cat("Fetching Hawaii HIR Tableau CSV endpoints...\n")
raw_date <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text("https://public.tableau.com/views/HawaiiCOVID-19VaccinationSummary/DATE.csv?:showVizHome=no")),
  show_col_types = FALSE
))
raw_summary <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text("https://public.tableau.com/views/HawaiiCOVID-19VaccinationSummary/SUMMARY.csv?:showVizHome=no")),
  show_col_types = FALSE,
  name_repair = "unique"
))
raw_age <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text("https://public.tableau.com/views/HawaiiCOVID-19VaccinationSummary/AGE.csv?:showVizHome=no")),
  show_col_types = FALSE
))

vroom::vroom_write(raw_date, "raw/hi_date_series.csv.gz", delim = ",")

age_distinct <- raw_age %>%
  distinct(
    `Age Bins (12+ to all)`,
    `% Total Dose 1 (with ceiling)`,
    `% Total Dose 2 (with ceiling)`,
    `% Total boosted`
  )
raw_age_combined <- raw_summary %>%
  left_join(age_distinct, by = "Age Bins (12+ to all)")
vroom::vroom_write(raw_age_combined, "raw/hi_age_summary.csv.gz", delim = ",")

# =============================================================================
# 2. Fetch VizQL SUMMARY session for 4 County KPIs + Statewide KPIs + Update Date
# =============================================================================
cat("Bootstrapping Hawaii HIR VizQL SUMMARY session for county KPIs...\n")
tb_base <- "https://public.tableau.com"
h <- httr::handle(tb_base)
r_start <- httr::POST(
  paste0(tb_base, "/vizql/w/HawaiiCOVID-19VaccinationSummary/v/SUMMARY/startSession/viewing?:embed=y&:showVizHome=no"),
  body = "",
  encode = "raw",
  handle = h,
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers("Accept" = "application/json"),
  httr::timeout(45)
)
httr::stop_for_status(r_start)
cfg <- jsonlite::fromJSON(httr::content(r_start, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
hdrs_resp <- httr::headers(r_start)
gsh_idx <- which(tolower(names(hdrs_resp)) == "global-session-header")
gsh <- if (length(gsh_idx) > 0) hdrs_resp[[gsh_idx[1]]] else ""
dash_name <- utils::URLdecode(cfg$sheetId)

req_hdrs <- c("Accept" = "text/javascript", "X-Tsi-Active-Tab" = dash_name)
if (nzchar(gsh)) req_hdrs["Global-Session-Header"] <- gsh

r_boot <- httr::POST(
  paste0(tb_base, cfg$vizql_root, "/bootstrapSession/sessions/", cfg$sessionid),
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
tvals <- build_type_vals(si$dataDictionary$presModelHolder$genDataDictionaryPresModel$dataSegments)
pmap <- si$vizData$presModelHolder$genPresModelMapPresModel$presModelMap

# Parse closeout / update date from 'Update Time' worksheet
upd_df <- decode_pane_columns(pmap[["Update Time"]]$presModelHolder$genVizDataPresModel$paneColumnsData, tvals)
as_of_date <- "2025-06-11"
if (!is.null(upd_df) && "MAX(date)" %in% names(upd_df)) {
  parsed_dt <- as.Date(sub("^[A-Za-z]+,\\s*", "", upd_df$`MAX(date)`[1]), format = "%B %d, %Y")
  if (!is.na(parsed_dt)) as_of_date <- as.character(parsed_dt)
}
cat("  Hawaii HIR closeout date:", as_of_date, "\n")

county_sheet_map <- c(
  "HAWAII"   = "Hawaii Summary KPI",
  "HONOLULU" = "Honolulu Summary: County Progress Bars (3)",
  "KAUAI"    = "Kauai Summary: County Progress Bars",
  "MAUI"     = "Maui Summary: County Progress Bars"
)

county_raw_list <- list()
for (cname in names(county_sheet_map)) {
  sh <- county_sheet_map[[cname]]
  cdf <- decode_pane_columns(pmap[[sh]]$presModelHolder$genVizDataPresModel$paneColumnsData, tvals)
  if (!is.null(cdf) && nrow(cdf) > 0) {
    cdf$county_clean <- cname
    cdf$as_of_date <- as_of_date
    county_raw_list[[cname]] <- cdf
  }
}
raw_county_vizql <- bind_rows(county_raw_list)
vroom::vroom_write(raw_county_vizql, "raw/hi_county_vizql.csv.gz", delim = ",")

# Statewide summary KPI sheets from VizQL
st_biv_pop_df <- decode_pane_columns(pmap[["Summary Bivalent Doses"]]$presModelHolder$genVizDataPresModel$paneColumnsData, tvals)
st_txt_2425_df <- decode_pane_columns(pmap[["Summary Bivalent Text 24-25"]]$presModelHolder$genVizDataPresModel$paneColumnsData, tvals)
state_pop <- if (!is.null(st_biv_pop_df)) parse_num(st_biv_pop_df$`AGG(Population (pm.Population Denominator))`[1]) else 1450589

# =============================================================================
# 3. Build Standardized Output: standard/data_respiratory.csv.gz
# =============================================================================

# A. Statewide ("15") weekly administration time series (2020-11-29 to 2025-06-08)
date_clean <- raw_date %>%
  transmute(
    time_dt = as.Date(`Date Administered Value`, format = "%m/%d/%Y"),
    dim = str_squish(Dimension),
    doses = parse_num(`Doses Administered`)
  ) %>%
  filter(!is.na(time_dt), !is.na(doses)) %>%
  group_by(time_dt, dim) %>%
  summarise(doses = sum(doses, na.rm = TRUE), .groups = "drop")

all_weeks <- tibble(time_dt = sort(unique(date_clean$time_dt)))

dim_wide <- date_clean %>%
  pivot_wider(names_from = dim, values_from = doses, values_fill = 0) %>%
  right_join(all_weeks, by = "time_dt") %>%
  arrange(time_dt) %>%
  mutate(across(-time_dt, ~ coalesce(.x, 0)))

# Helper: cumulative sum that remains NA prior to first non-zero administration week
cum_from_launch <- function(x) {
  nz <- which(x > 0)
  if (length(nz) == 0) return(rep(NA_real_, length(x)))
  cs <- cumsum(x)
  if (nz[1] > 1L) cs[seq_len(nz[1] - 1L)] <- NA_real_
  cs
}

weekly_total <- rowSums(select(dim_wide, -time_dt), na.rm = TRUE)
cum_1dose <- cum_from_launch(dim_wide$`At Least One Dose`)
cum_primary <- cum_from_launch(dim_wide$`Completed Primary Series`)
cum_booster <- cum_from_launch(dim_wide$`First Booster`)
cum_bivalent <- cum_from_launch(dim_wide$`Bivalent Booster`)
cum_2324 <- cum_from_launch(dim_wide$`2023-24 COVID-19 Vaccine`)
cum_2425 <- cum_from_launch(dim_wide$`2024-25 COVID-19 Vaccine`)

df_state_ts <- tibble(
  geography = "15",
  time = as.character(dim_wide$time_dt),
  age = "All",
  iis_covid_weekly_doses = weekly_total,
  iis_covid_cumulative_doses = cumsum(weekly_total),
  iis_covid_1dose_count = cum_1dose,
  iis_covid_1dose_rate = round(pmin(cum_1dose / state_pop * 100, 100), 2),
  iis_covid_primary_count = cum_primary,
  iis_covid_primary_rate = round(pmin(cum_primary / state_pop * 100, 100), 2),
  iis_covid_booster_rate = round(pmin(cum_booster / state_pop * 100, 100), 2),
  iis_covid_bivalent_count = cum_bivalent,
  iis_covid_bivalent_rate = round(pmin(cum_bivalent / state_pop * 100, 100), 2),
  iis_covid_2324_count = cum_2324,
  iis_covid_2324_rate = round(pmin(cum_2324 / state_pop * 100, 100), 2),
  iis_covid_2425_count = cum_2425,
  iis_covid_2425_rate = round(pmin(cum_2425 / state_pop * 100, 100), 2)
)

# B. Statewide ("15") 9 age cohorts as of closeout date (2025-06-11)
alias_col <- grep("^Age Bins \\(12\\+ to all\\) \\(alias\\)", names(raw_age_combined), value = TRUE)[1]
df_state_age <- raw_age_combined %>%
  transmute(
    geography = "15",
    time = as_of_date,
    age = str_squish(as.character(.data[[alias_col]])),
    iis_covid_1dose_rate = parse_pct_100(`% Total Dose 1 (with ceiling)`),
    iis_covid_primary_rate = parse_pct_100(`% Total Dose 2 (with ceiling)`),
    iis_covid_booster_rate = parse_pct_100(`% Total boosted`),
    iis_covid_bivalent_rate = parse_pct_100(`% Total bivalent var. pop`),
    iis_covid_2324_count = parse_num(`!3 Total Uptodate`),
    iis_covid_2324_rate = parse_pct_100(`!3 % Total Uptodate (pm.Population Denominator)`),
    iis_covid_2425_count = parse_num(`!3 Total Uptodate 24-25`),
    iis_covid_2425_rate = parse_pct_100(`!3 % Total Uptodate (pm.Population Denominator) 24-25`),
    iis_covid_recent12m_rate = parse_pct_100(`!2 % Total Vaccinated in last x months (pm.Population Denominator)`)
  ) %>%
  filter(!is.na(age), nzchar(age))

# C. All 4 reporting Hawaii counties (15001, 15003, 15007, 15009) as of closeout date
df_counties <- raw_county_vizql %>%
  left_join(hi_fips, by = "county_clean") %>%
  transmute(
    geography = geography,
    time = as_of_date,
    age = "All",
    iis_covid_cumulative_doses = parse_num(`AGG(Total Doses Administered)`),
    iis_covid_bivalent_count = parse_num(`AGG(Total bivalent count)`),
    iis_covid_bivalent_rate = parse_pct_100(`AGG(% Total bivalent var. pop)`),
    iis_covid_2324_count = parse_num(`AGG(!3 Total Uptodate)`),
    iis_covid_2324_rate = parse_pct_100(`AGG(!3 % Total Uptodate (pm.Population Denominator))`),
    iis_covid_2425_count = parse_num(`AGG(!3 Total Uptodate 23-25)`) - parse_num(`AGG(!3 Total Uptodate)`),
    iis_covid_2425_rate = parse_pct_100(`AGG(!3 % Total Uptodate (pm.Population Denominator) 24-25)`),
    iis_covid_recent12m_count = parse_num(`AGG(!2 Total Vaccinated in last x months)`),
    iis_covid_recent12m_rate = parse_pct_100(`AGG(!2 % Total Vaccinated in last x months (pm.Population Denominator))`)
  ) %>%
  filter(!is.na(geography))

# D. Statewide ("15", age = "All") summary snapshot as of closeout date (2025-06-11)
tot_doses_all <- sum(weekly_total, na.rm = TRUE)
tot_1dose_all <- sum(dim_wide$`At Least One Dose`, na.rm = TRUE)
tot_primary_all <- sum(dim_wide$`Completed Primary Series`, na.rm = TRUE)
tot_biv_cnt <- sum(df_counties$iis_covid_bivalent_count, na.rm = TRUE)
tot_2324_cnt <- sum(df_state_age$iis_covid_2324_count, na.rm = TRUE)
tot_2425_cnt <- sum(df_state_age$iis_covid_2425_count, na.rm = TRUE)
tot_rec12m_cnt <- sum(df_counties$iis_covid_recent12m_count, na.rm = TRUE)

st_rate_2425 <- if (!is.null(st_txt_2425_df)) {
  parse_pct_100(st_txt_2425_df$`AGG(!3 % Total Uptodate (pm.Population Denominator) 24-25)`[1])
} else {
  round(tot_2425_cnt / state_pop * 100, 2)
}
st_rate_2324 <- if (!is.null(st_txt_2425_df)) {
  parse_pct_100(st_txt_2425_df$`AGG(!3 % Total Uptodate (pm.Population Denominator))`[1])
} else {
  round(tot_2324_cnt / state_pop * 100, 2)
}

df_state_snap <- tibble(
  geography = "15",
  time = as_of_date,
  age = "All",
  iis_covid_cumulative_doses = tot_doses_all,
  iis_covid_1dose_count = tot_1dose_all,
  iis_covid_1dose_rate = round(pmin(tot_1dose_all / state_pop * 100, 100), 2),
  iis_covid_primary_count = tot_primary_all,
  iis_covid_primary_rate = round(pmin(tot_primary_all / state_pop * 100, 100), 2),
  iis_covid_bivalent_count = tot_biv_cnt,
  iis_covid_bivalent_rate = round(pmin(tot_biv_cnt / state_pop * 100, 100), 2),
  iis_covid_2324_count = tot_2324_cnt,
  iis_covid_2324_rate = st_rate_2324,
  iis_covid_2425_count = tot_2425_cnt,
  iis_covid_2425_rate = st_rate_2425,
  iis_covid_recent12m_count = tot_rec12m_cnt,
  iis_covid_recent12m_rate = round(pmin(tot_rec12m_cnt / state_pop * 100, 100), 2)
)

data_respiratory <- bind_rows(
  df_state_ts,
  df_state_snap,
  df_state_age,
  df_counties
) %>%
  select(
    geography, time, age,
    iis_covid_weekly_doses, iis_covid_cumulative_doses,
    iis_covid_1dose_count, iis_covid_1dose_rate,
    iis_covid_primary_count, iis_covid_primary_rate,
    iis_covid_booster_rate,
    iis_covid_bivalent_count, iis_covid_bivalent_rate,
    iis_covid_2324_count, iis_covid_2324_rate,
    iis_covid_2425_count, iis_covid_2425_rate,
    iis_covid_recent12m_count, iis_covid_recent12m_rate
  ) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("Saved HI standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  date_rows = nrow(raw_date),
  age_rows = nrow(raw_age_combined),
  county_rows = nrow(raw_county_vizql),
  date_hash = digest::digest(raw_date),
  age_hash = digest::digest(raw_age_combined),
  county_hash = digest::digest(raw_county_vizql)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Hawaii HIR ingestion complete!\n")
