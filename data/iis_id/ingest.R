# =============================================================================
# Idaho Immunization Reminder Information System (IRIS) COVID-19 Data Ingestion
# Source: Idaho Department of Health and Welfare (IDHW), Division of Public
#   Health — COVID-19 Vaccine Data Dashboard (Tableau Public)
#   https://public.tableau.com/views/COVID-19VaccineDataDashboard/VaccineUptakeIdahoIIS
# Coverage:
#   1. All 44 Idaho counties (16001–16087) via VaccineUptakeIdahoIIS CSV + VizQL
#   2. Statewide ("16") 16 granular age cohorts (0-4..85+, 0-17, 18-64, 65+, All)
#      via LandingPage.csv
#   3. Statewide ("16") daily cumulative administration time series
#      (2020-12-14 through 2025-05-15) via VizQL Daily Doses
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
  dcf::dcf_datapackage_init("iis_id", dir = "standard", quiet = TRUE)
}

process <- dcf::dcf_process_record()

# Load Idaho FIPS lookup (State = "16", 44 counties)
all_fips <- vroom::vroom(
  "../../resources/all_fips.csv.gz",
  show_col_types = FALSE,
  col_types = list(geography = "c")
)
id_fips <- all_fips %>%
  filter(state == "ID", nchar(geography) == 5) %>%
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
  s <- as.character(x)
  s[s %in% c("%null%", "null", "NULL", "N/A", "*")] <- NA_character_
  suppressWarnings(as.numeric(gsub("[%,]", "", s)))
}

parse_pct_100 <- function(x) {
  s <- as.character(x)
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
  all_panes <- list()
  for (p_idx in seq_along(pcd$paneColumnsList)) {
    pane_cols <- pcd$paneColumnsList[[p_idx]]$vizPaneColumns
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
    if (length(lens) > 0) {
      target_n <- max(lens)
      all_panes[[p_idx]] <- as_tibble(out[lens == target_n], .name_repair = "unique")
    }
  }
  if (length(all_panes) == 0) return(NULL)
  bind_rows(all_panes)
}

# =============================================================================
# 1. Fetch CSV endpoints: VaccineUptakeIdahoIIS.csv & LandingPage.csv
# =============================================================================
cat("Fetching Idaho IRIS Tableau CSV endpoints...\n")
raw_uptake_csv <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text("https://public.tableau.com/views/COVID-19VaccineDataDashboard/VaccineUptakeIdahoIIS.csv?:showVizHome=no")),
  show_col_types = FALSE
))
raw_landing <- suppressWarnings(readr::read_csv(
  I(fetch_csv_text("https://public.tableau.com/views/COVID-19VaccineDataDashboard/LandingPage.csv?:showVizHome=no")),
  show_col_types = FALSE
))
vroom::vroom_write(raw_landing, "raw/id_landing_age.csv.gz", delim = ",")

# =============================================================================
# 2. Bootstrap VizQL VaccineUptakeIdahoIIS for County Map & Daily Doses
# =============================================================================
cat("Bootstrapping Idaho IRIS VizQL session for County Map & Daily Doses...\n")
tb_base <- "https://public.tableau.com"
h <- httr::handle(tb_base)
r_start <- httr::POST(
  paste0(tb_base, "/vizql/w/COVID-19VaccineDataDashboard/v/VaccineUptakeIdahoIIS/startSession/viewing?:embed=y&:showVizHome=no"),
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

raw_county_map <- decode_pane_columns(
  pmap[["County Map"]]$presModelHolder$genVizDataPresModel$paneColumnsData,
  tvals
) %>%
  left_join(
    raw_uptake_csv %>% select(County1, PHD, csv_booster_pct = Map_Field_Dosetype),
    by = "County1"
  )
vroom::vroom_write(raw_county_map, "raw/id_county_vizql.csv.gz", delim = ",")

raw_daily <- decode_pane_columns(
  pmap[["Daily Doses"]]$presModelHolder$genVizDataPresModel$paneColumnsData,
  tvals
)
vroom::vroom_write(raw_daily, "raw/id_daily_doses.csv.gz", delim = ",")

# Determine closeout date from Daily Doses max date (fallback 2025-05-15)
daily_clean <- raw_daily %>%
  transmute(
    time = substr(str_squish(`DAY(Date)`), 1, 10),
    doses_admin = parse_num(`SUM(Administered)`)
  ) %>%
  filter(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", time), !is.na(doses_admin)) %>%
  group_by(time) %>%
  summarise(iis_covid_doses_administered = max(doses_admin, na.rm = TRUE), .groups = "drop") %>%
  arrange(time)

as_of_date <- if (nrow(daily_clean) > 0) max(daily_clean$time) else "2025-05-15"
cat("  Idaho IRIS closeout date:", as_of_date, "(", nrow(daily_clean), "daily dates )\n")

# =============================================================================
# 3. Build Standardized Output: standard/data_respiratory.csv.gz
# =============================================================================

# A. Statewide ("16") 16 granular age cohorts on closeout date
measure_map <- c(
  "Number of people with at least one dose"            = "iis_covid_1dose_count",
  "Percent of population with at least one dose"       = "iis_covid_1dose_rate",
  "Number of people with complete primary series"      = "iis_covid_count",
  "Percent of population with complete primary series" = "iis_covid_rate",
  "Number of people with bivalent booster"             = "iis_covid_booster_count",
  "Percent of population with bivalent booster dose"   = "iis_covid_booster_rate"
)

df_state_age <- raw_landing %>%
  mutate(
    age = case_when(
      Agegroup == "All Ages"       ~ "All",
      Agegroup == "Subtotal 0-17"  ~ "0-17",
      Agegroup == "Subtotal 18-64" ~ "18-64",
      Agegroup == "Subtotal 65+"   ~ "65+",
      TRUE                         ~ str_squish(as.character(Agegroup))
    ),
    measure = measure_map[str_squish(`Measure Names`)],
    raw_val = parse_num(`Measure Values`),
    val = ifelse(grepl("_rate$", measure), round(pmin(raw_val * 100, 100), 2), round(raw_val))
  ) %>%
  filter(!is.na(measure), !is.na(val)) %>%
  group_by(age, measure) %>%
  summarise(val = first(val), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  mutate(geography = "16", time = as_of_date)

# B. Statewide ("16", age = "All") daily cumulative doses time series
df_state_daily <- daily_clean %>%
  mutate(geography = "16", age = "All")

# Merge statewide daily series + age cohorts cleanly on (geography, time, age)
df_state_all <- full_join(
  df_state_daily,
  df_state_age,
  by = c("geography", "time", "age")
)

# C. All 44 Idaho counties (16001–16087, excluding PHD aggregates)
df_counties <- raw_county_map %>%
  mutate(
    county_clean = County1 %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  filter(!grepl("^PHD\\b", county_clean)) %>%
  inner_join(id_fips, by = "county_clean") %>%
  mutate(
    pop = parse_num(`SUM(Population)`),
    sip = coalesce(parse_num(`SUM(Series in progress)`), 0),
    full = parse_num(`SUM(Fully Vaccinated)`),
    biv = parse_num(`SUM(Bivalent Booster)`),
    biv_pct = parse_pct_100(`SUM(Map_Field_Dosetype)`),
    time = as_of_date,
    age = "All",
    iis_covid_1dose_count = full + sip,
    iis_covid_1dose_rate = round(pmin((full + sip) / pop * 100, 100), 2),
    iis_covid_count = full,
    iis_covid_rate = round(pmin(full / pop * 100, 100), 2),
    iis_covid_booster_count = biv,
    iis_covid_booster_rate = biv_pct
  ) %>%
  select(
    geography, time, age,
    iis_covid_1dose_count, iis_covid_1dose_rate,
    iis_covid_count, iis_covid_rate,
    iis_covid_booster_count, iis_covid_booster_rate
  )

cat("  Matched Idaho counties:", n_distinct(df_counties$geography), "of 44\n")

data_respiratory <- bind_rows(df_state_all, df_counties) %>%
  select(
    geography, time, age,
    iis_covid_doses_administered,
    iis_covid_1dose_count, iis_covid_1dose_rate,
    iis_covid_count, iis_covid_rate,
    iis_covid_booster_count, iis_covid_booster_rate
  ) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("Saved ID standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  landing_rows = nrow(raw_landing),
  county_rows = nrow(raw_county_map),
  daily_rows = nrow(raw_daily),
  landing_hash = digest::digest(raw_landing),
  county_hash = digest::digest(raw_county_map),
  daily_hash = digest::digest(raw_daily)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Idaho IRIS ingestion complete!\n")
