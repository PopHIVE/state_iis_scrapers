# =============================================================================
# Kansas Immunization Information System (KSWebIZ) Influenza & COVID-19 Ingestion
# Source 1: KDHE Seasonal Influenza Vaccination Dashboard (KSWebIZ)
#   https://kshealthdata.kdhe.ks.gov/t/KDHE/views/Fludb-StateView1/db-Overview
# Source 2: KDHE COVID-19 Vaccine Coverage Dashboard (KSWebIZ)
#   https://kshealthdata.kdhe.ks.gov/t/KDHE/views/COVID-19VaccineDashboard/LandingPage
# Coverage:
#   - All 105 Kansas counties (20001–20209) + Statewide ("20")
#   - 8 seasonal influenza seasons (2019-20 through 2026-27) + monthly & age data
#   - 6 COVID-19 vaccine formulas/seasons (Pandemic Monovalent through 2026-27)
#     + weekly statewide doses & age cohorts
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
  dcf::dcf_datapackage_init("iis_ks", dir = "standard", quiet = TRUE)
}

process <- dcf::dcf_process_record()

# Load Kansas FIPS lookup (State = "20", 105 counties)
all_fips <- vroom::vroom(
  "../../resources/all_fips.csv.gz",
  show_col_types = FALSE,
  col_types = list(geography = "c")
)
ks_fips <- all_fips %>%
  filter(state == "KS", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ks_base <- "https://kshealthdata.kdhe.ks.gov"
ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_csv_text <- function(url) {
  resp <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(resp)
  httr::content(resp, as = "text", encoding = "UTF-8")
}

parse_num <- function(x) {
  s <- str_squish(as.character(x))
  s[s %in% c("%null%", "null", "NULL", "N/A", "*", "")] <- NA_character_
  suppressWarnings(as.numeric(gsub("[%,]", "", s)))
}

parse_pct_100 <- function(x) {
  s <- str_squish(as.character(x))
  has_pct <- grepl("%", s, fixed = TRUE) & !grepl("^%null%$", s)
  v <- parse_num(s)
  v <- ifelse(!is.na(v) & !has_pct & v <= 1.5, v * 100, v)
  round(pmin(v, 100), 2)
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

norm_flu_season <- function(s) {
  # e.g. "2026 to 2027" -> "2026-27"
  s_clean <- str_squish(as.character(s))
  y1 <- substr(s_clean, 1, 4)
  y2 <- substr(s_clean, nchar(s_clean) - 1, nchar(s_clean))
  paste0(y1, "-", y2)
}

month_end_date <- function(yr, mo) {
  vapply(seq_along(yr), function(i) {
    if (is.na(yr[i]) || is.na(mo[i])) return(NA_character_)
    d1 <- as.Date(sprintf("%04d-%02d-01", yr[i], mo[i]))
    as.character(seq(d1, length.out = 2, by = "1 month")[2] - 1L)
  }, character(1))
}

# =============================================================================
# PART 1: Active KSWebIZ Seasonal Influenza (Fludb-StateView1, 8 Seasons)
# =============================================================================
cat("Fetching Kansas KSWebIZ Seasonal Influenza CSV endpoints...\n")
flu_q <- "?:embed=y&:isGuestRedirectFromVizportal=y&:showVizHome=no"
raw_flu_maps <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text(paste0(ks_base, "/t/KDHE/views/Fludb-StateView1/db-Maps.csv", flu_q))),
  show_col_types = FALSE
))
raw_flu_overview <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text(paste0(ks_base, "/t/KDHE/views/Fludb-StateView1/db-Overview.csv", flu_q))),
  show_col_types = FALSE
))
raw_flu_demo <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text(paste0(ks_base, "/t/KDHE/views/Fludb-StateView1/db-Demographics.csv", flu_q))),
  show_col_types = FALSE,
  name_repair = "unique"
))

vroom::vroom_write(raw_flu_maps, "raw/ks_flu_maps.csv.gz", delim = ",")
vroom::vroom_write(raw_flu_overview, "raw/ks_flu_overview.csv.gz", delim = ",")
vroom::vroom_write(raw_flu_demo, "raw/ks_flu_demographics.csv.gz", delim = ",")

flu_mo_map <- c(
  "aug" = 8L, "sep" = 9L, "oct" = 10L, "nov" = 11L, "dec" = 12L,
  "jan" = 1L, "feb" = 2L, "mar" = 3L, "apr" = 4L, "may" = 5L,
  "jun" = 6L, "june" = 6L, "jul" = 7L, "july" = 7L
)

df_flu_monthly <- raw_flu_overview %>%
  filter(!is.na(CalcRate)) %>%
  mutate(
    season = norm_flu_season(Season),
    start_yr = as.integer(substr(str_squish(Season), 1, 4)),
    end_yr = as.integer(substr(str_squish(Season), nchar(str_squish(Season)) - 3, nchar(str_squish(Season)))),
    mo = flu_mo_map[tolower(str_squish(`Flu Month`))],
    yr = ifelse(mo >= 8L, start_yr, end_yr),
    time = month_end_date(yr, mo),
    geography = "20",
    age = "All",
    inc_rate = parse_num(CalcRate),
    iis_flu_count = round(parse_num(`Running Sum of Pid Per Month Per Season`)),
    iis_flu_monthly_count = round(parse_num(`Pid Per Month Per Season`))
  ) %>%
  filter(!is.na(time), !is.na(season)) %>%
  arrange(season, time) %>%
  group_by(season) %>%
  mutate(iis_flu_rate = round(pmin(cumsum(coalesce(inc_rate, 0)), 100), 2)) %>%
  ungroup() %>%
  select(geography, time, season, age, iis_flu_count, iis_flu_rate, iis_flu_monthly_count)

flu_season_end <- df_flu_monthly %>%
  group_by(season) %>%
  summarise(time = max(time), .groups = "drop")

df_flu_age <- raw_flu_demo %>%
  mutate(
    season = norm_flu_season(Season),
    age = str_replace(str_squish(`Age Category (Years)`), "\\s+to\\s+", "-"),
    geography = "20",
    iis_flu_count = round(parse_num(`Vaccine Count`)),
    iis_flu_rate = round(pmin(parse_num(CalcRate), 100), 2)
  ) %>%
  inner_join(flu_season_end, by = "season") %>%
  filter(!is.na(age), !is.na(iis_flu_rate)) %>%
  select(geography, time, season, age, iis_flu_count, iis_flu_rate)

df_flu_county <- raw_flu_maps %>%
  filter(!is.na(County)) %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(County, "\\s+County$"))),
    season = norm_flu_season(Season),
    age = "All",
    iis_flu_count = round(parse_num(`Vaccine Count`)),
    iis_flu_rate = round(pmin(parse_num(`Percent Vaccinated`), 100), 2)
  ) %>%
  inner_join(ks_fips, by = "county_clean") %>%
  inner_join(flu_season_end, by = "season") %>%
  select(geography, time, season, age, iis_flu_count, iis_flu_rate)

cat("  Matched KS influenza counties:", n_distinct(df_flu_county$geography), "of 105 across", n_distinct(df_flu_county$season), "seasons\n")

data_flu <- bind_rows(df_flu_monthly, df_flu_age, df_flu_county) %>%
  select(geography, time, season, age, iis_flu_count, iis_flu_rate, iis_flu_monthly_count) %>%
  arrange(geography, time, season, age)

vroom::vroom_write(data_flu, "standard/data_flu.csv.gz", delim = ",")
cat("Saved KS standard/data_flu.csv.gz:", nrow(data_flu), "rows x", ncol(data_flu), "cols\n")

# =============================================================================
# PART 2: Active KSWebIZ COVID-19 Coverage (COVID-19VaccineDashboard, 6 Formulas)
# =============================================================================
cat("Bootstrapping Kansas KSWebIZ COVID-19 VizQL sessions (CountyCoverage & LandingPage)...\n")

map_covid_season <- function(v) {
  vl <- tolower(str_squish(as.character(v)))
  case_when(
    grepl("2026-2027", vl) ~ "2026-27",
    grepl("2025-2026", vl) ~ "2025-26",
    grepl("2024-2025", vl) ~ "2024-25",
    grepl("2023-2024", vl) ~ "2023-24",
    grepl("bivalent", vl)  ~ "2022-23 Bivalent",
    grepl("pandemic", vl)  ~ "Pandemic Monovalent",
    TRUE                   ~ NA_character_
  )
}

start_ks_vizql <- function(view_slug) {
  h <- httr::handle(ks_base)
  r_start <- httr::POST(
    paste0(ks_base, "/vizql/t/KDHE/w/COVID-19VaccineDashboard/v/", view_slug, "/startSession/viewing", flu_q),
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
  hdrs <- httr::headers(r_start)
  gsh_idx <- which(tolower(names(hdrs)) == "global-session-header")
  gsh <- if (length(gsh_idx) > 0) hdrs[[gsh_idx[1]]] else ""
  dash <- utils::URLdecode(cfg$sheetId)
  req <- c("Accept" = "text/javascript", "X-Tsi-Active-Tab" = dash)
  if (nzchar(gsh)) req["Global-Session-Header"] <- gsh

  r_boot <- httr::POST(
    paste0(ks_base, cfg$vizql_root, "/bootstrapSession/sessions/", cfg$sessionid),
    body = list(sheet_id = dash),
    encode = "form",
    handle = h,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(.headers = req),
    httr::timeout(60)
  )
  httr::stop_for_status(r_boot)
  chunks <- parse_vizql_chunks(httr::content(r_boot, as = "text", encoding = "UTF-8"))
  si <- chunks[[2]]$secondaryInfo$presModelMap
  list(
    handle = h,
    cfg = cfg,
    dash = dash,
    req = req,
    segs = si$dataDictionary$presModelHolder$genDataDictionaryPresModel$dataSegments,
    pmap = si$vizData$presModelHolder$genPresModelMapPresModel$presModelMap
  )
}

filter_ks_vizql <- function(sess, filter_ws, vt_label) {
  rc <- httr::POST(
    paste0(ks_base, sess$cfg$vizql_root, "/sessions/", sess$cfg$sessionid, "/commands/tabdoc/categorical-filter"),
    body = list(
      visualIdPresModel = jsonlite::toJSON(list(worksheet = filter_ws, dashboard = sess$dash), auto_unbox = TRUE),
      globalFieldName   = "[federated.1snvd6c1elz79p1gubedp1acwyul].[none:Vax Type:nk]",
      membershipTarget  = "filter",
      filterUpdateType  = "filter-replace",
      filterValues      = jsonlite::toJSON(vt_label)
    ),
    encode = "form",
    handle = sess$handle,
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(.headers = sess$req),
    httr::timeout(45)
  )
  httr::stop_for_status(rc)
  cmd_obj <- jsonlite::fromJSON(httr::content(rc, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  apm <- cmd_obj$vqlCmdResponse$layoutStatus$applicationPresModel
  new_segs <- apm$dataDictionary$dataSegments
  if (!is.null(new_segs)) {
    for (sk in names(new_segs)) sess$segs[[sk]] <- new_segs[[sk]]
  }
  zones <- apm$workbookPresModel$dashboardPresModel$zones
  zmap <- list()
  if (!is.null(zones)) {
    for (zv in zones) {
      if (!is.null(zv$worksheet) && !is.null(zv$presModelHolder$visual$vizData$paneColumnsData)) {
        zmap[[zv$worksheet]] <- zv$presModelHolder$visual$vizData$paneColumnsData
      }
    }
  }
  list(sess = sess, zmap = zmap, tvals = build_type_vals(sess$segs))
}

vax_types <- c(
  "2026-2027 Updated",
  "2025-2026 Updated",
  "2024-2025 Updated",
  "2023-2024 Updated",
  "Bivalent Booster",
  "Pandemic Monovalent"
)

# 2A. LandingPage: weekly doses (all 6 formulas) + statewide totals & age cohorts
sess_lp <- start_ks_vizql("LandingPage")
tvals_lp0 <- build_type_vals(sess_lp$segs)

raw_covid_weekly <- decode_pane_columns(
  sess_lp$pmap[["Doses by Date"]]$presModelHolder$genVizDataPresModel$paneColumnsData,
  tvals_lp0
)
vroom::vroom_write(raw_covid_weekly, "raw/ks_covid_weekly_vizql.csv.gz", delim = ",")

extract_lp_state <- function(get_pcd_fn, tv, vt_label) {
  s_season <- map_covid_season(vt_label)
  p_df <- decode_pane_columns(get_pcd_fn("State Total|Pan|Revised"), tv)
  r_df <- decode_pane_columns(get_pcd_fn("State Total|Pan|Revised Percent"), tv)
  d_df <- decode_pane_columns(get_pcd_fn("State Total|Pa|Doses Revised"), tv)
  a_df <- decode_pane_columns(get_pcd_fn("Age|STatewide"), tv)

  st_row <- tibble(
    season = s_season,
    age = "All",
    iis_covid_count = if (!is.null(p_df)) round(parse_num(p_df$`SUM(PeopleVax)`[1])) else NA_real_,
    iis_covid_rate = if (!is.null(r_df)) parse_pct_100(r_df$`SUM(Rate)`[1]) else NA_real_,
    iis_covid_doses_administered = if (!is.null(d_df)) round(parse_num(d_df$`SUM(Doses Admin)`[1])) else NA_real_
  )

  age_rows <- if (!is.null(a_df) && nrow(a_df) > 0) {
    a_df %>%
      transmute(
        season = s_season,
        age = str_replace(str_squish(`Age Group`), "\\s+to\\s+", "-"),
        iis_covid_count = round(parse_num(`ATTR(Suppression Rules)`)),
        iis_covid_rate = parse_pct_100(`Rate Suppress`),
        iis_covid_doses_administered = NA_real_
      )
  } else {
    tibble()
  }
  bind_rows(st_row, age_rows)
}

lp_state_list <- list()
lp_state_list[[1L]] <- extract_lp_state(
  function(sh) sess_lp$pmap[[sh]]$presModelHolder$genVizDataPresModel$paneColumnsData,
  tvals_lp0,
  vax_types[1L]
)

for (vt in vax_types[-1L]) {
  res_lp <- filter_ks_vizql(sess_lp, "State Total|Pan|Revised", vt)
  sess_lp <- res_lp$sess
  lp_state_list[[length(lp_state_list) + 1L]] <- extract_lp_state(
    function(sh) {
      if (!is.null(res_lp$zmap[[sh]])) res_lp$zmap[[sh]]
      else sess_lp$pmap[[sh]]$presModelHolder$genVizDataPresModel$paneColumnsData
    },
    res_lp$tvals,
    vt
  )
}
raw_covid_state <- bind_rows(lp_state_list)
vroom::vroom_write(raw_covid_state, "raw/ks_covid_state_vizql.csv.gz", delim = ",")

# 2B. CountyCoverage: all 105 KS counties across all 6 vaccine formulas
sess_co <- start_ks_vizql("CountyCoverage")
tvals_co0 <- build_type_vals(sess_co$segs)

# Reference true un-duplicated Allen County counts across all 6 formulas from County Rates|Chart
allen_ref <- decode_pane_columns(
  sess_co$pmap[["County Rates|Chart"]]$presModelHolder$genVizDataPresModel$paneColumnsData,
  tvals_co0
) %>%
  transmute(
    season = map_covid_season(`Dose Type`),
    allen_true_pvax = parse_num(`ATTR(PeopleVax)`)
  )

extract_co_map <- function(pcd, tv, vt_label) {
  s_season <- map_covid_season(vt_label)
  dfm <- decode_pane_columns(pcd, tv)
  if (is.null(dfm) || nrow(dfm) == 0) return(tibble())
  dfm %>%
    mutate(
      season = s_season,
      raw_doses = parse_num(`SUM(Doses Admin)`),
      raw_pvax = parse_num(`SUM(PeopleVax)`),
      raw_rate = parse_num(`SUM(Rate)`)
    ) %>%
    left_join(allen_ref, by = "season") %>%
    mutate(
      allen_map_pvax = raw_pvax[match("ALLEN", toupper(str_squish(County)))],
      dup_factor = ifelse(
        !is.na(allen_map_pvax) & !is.na(allen_true_pvax) & allen_true_pvax > 0,
        round(allen_map_pvax / allen_true_pvax),
        5
      )
    )
}

co_map_list <- list()
co_map_list[[1L]] <- extract_co_map(
  sess_co$pmap[["Revised Map"]]$presModelHolder$genVizDataPresModel$paneColumnsData,
  tvals_co0,
  vax_types[1L]
)

for (vt in vax_types[-1L]) {
  res_co <- filter_ks_vizql(sess_co, "Updated Ratefile", vt)
  sess_co <- res_co$sess
  pcd_map <- if (!is.null(res_co$zmap[["Revised Map"]])) {
    res_co$zmap[["Revised Map"]]
  } else {
    sess_co$pmap[["Revised Map"]]$presModelHolder$genVizDataPresModel$paneColumnsData
  }
  co_map_list[[length(co_map_list) + 1L]] <- extract_co_map(pcd_map, res_co$tvals, vt)
}

raw_covid_county <- bind_rows(co_map_list)
vroom::vroom_write(raw_covid_county, "raw/ks_covid_county_vizql.csv.gz", delim = ",")

# Build standardized COVID-19 dataset
df_covid_weekly <- raw_covid_weekly %>%
  transmute(
    geography = "20",
    time = substr(str_squish(`WEEK(Vaccination Date)`), 1, 10),
    season = map_covid_season(Dosetype),
    age = "All",
    iis_covid_weekly_doses = round(parse_num(`SUM(Number of Doses)`))
  ) %>%
  filter(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", time), !is.na(season), !is.na(iis_covid_weekly_doses)) %>%
  arrange(season, time) %>%
  group_by(season) %>%
  mutate(iis_covid_cumulative_doses = cumsum(iis_covid_weekly_doses)) %>%
  ungroup()

covid_season_end <- df_covid_weekly %>%
  group_by(season) %>%
  summarise(time = max(time), .groups = "drop")

df_covid_state_snap <- raw_covid_state %>%
  inner_join(covid_season_end, by = "season") %>%
  mutate(geography = "20") %>%
  select(geography, time, season, age, iis_covid_doses_administered, iis_covid_count, iis_covid_rate)

df_covid_state_all <- full_join(
  df_covid_weekly,
  df_covid_state_snap,
  by = c("geography", "time", "season", "age")
)

df_covid_county <- raw_covid_county %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(County, "\\s+County$"))),
    age = "All",
    iis_covid_doses_administered = round(raw_doses),
    iis_covid_count = round(raw_pvax / dup_factor),
    iis_covid_rate = round(pmin(raw_rate / dup_factor * 100, 100), 2)
  ) %>%
  inner_join(ks_fips, by = "county_clean") %>%
  inner_join(covid_season_end, by = "season") %>%
  select(geography, time, season, age, iis_covid_doses_administered, iis_covid_count, iis_covid_rate)

cat("  Matched KS COVID-19 counties:", n_distinct(df_covid_county$geography), "of 105 across", n_distinct(df_covid_county$season), "formulas\n")

data_covid <- bind_rows(df_covid_state_all, df_covid_county) %>%
  select(
    geography, time, season, age,
    iis_covid_weekly_doses, iis_covid_cumulative_doses,
    iis_covid_doses_administered, iis_covid_count, iis_covid_rate
  ) %>%
  arrange(geography, time, season, age)

vroom::vroom_write(data_covid, "standard/data_covid.csv.gz", delim = ",")
cat("Saved KS standard/data_covid.csv.gz:", nrow(data_covid), "rows x", ncol(data_covid), "cols\n")

raw_state <- list(
  flu_maps_rows = nrow(raw_flu_maps),
  flu_overview_rows = nrow(raw_flu_overview),
  flu_demo_rows = nrow(raw_flu_demo),
  covid_county_rows = nrow(raw_covid_county),
  covid_state_rows = nrow(raw_covid_state),
  covid_weekly_rows = nrow(raw_covid_weekly),
  flu_maps_hash = digest::digest(raw_flu_maps),
  covid_county_hash = digest::digest(raw_covid_county),
  covid_state_hash = digest::digest(raw_covid_state)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Kansas KSWebIZ ingestion complete!\n")
