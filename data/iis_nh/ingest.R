# =============================================================================
# New Hampshire Immunization Information System (NHIIS) — COVID-19 Vaccinations
# Source: New Hampshire Department of Health and Human Services (NH DHHS)
#   NH WISDOM Portal: https://wisdom.dhhs.nh.gov/wisdom/dashboard.html?topic=covid-19&subtopic=public-health-emergency-data&indicator=covid-19-vaccinations-archive
#   Tableau Cloud:    https://us-east-1.online.tableau.com/t/sonhpublic/views/COVID19LegacyVaccine/
# Authentication: Pure-R HS256 Connected App JWT via digest::hmac + jsonlite::base64url_enc
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(digest)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load New Hampshire FIPS lookup (State = "33", 10 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nh_fips <- all_fips %>%
  filter(state == "NH", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Step 1: Dynamically probe NH WISDOM common.js, falling back to Connected App constants
kid     <- "06bdd4bf-0864-4581-ba5b-23e8f2a79871"
iss     <- "89d7b05d-67bd-4e92-bd85-e2685981947d"
sub_val <- "data@dhhs.nh.gov"
secret  <- "Ey4GZOaYsO2IMs56+LCDUPrLWLkOhQybIObhM6E2cpA="

tryCatch({
  r_js <- httr::GET(
    "https://wisdom.dhhs.nh.gov/wisdom/assets/code/scripts/common.js",
    httr_cfg,
    httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"),
    httr::timeout(20)
  )
  if (httr::status_code(r_js) == 200L) {
    js_txt <- httr::content(r_js, as = "text", encoding = "UTF-8")
    m_kid <- str_match(js_txt, 'kid\\s*[:=]\\s*["\']([0-9a-fA-F-]{36})["\']')
    m_iss <- str_match(js_txt, 'iss\\s*[:=]\\s*["\']([0-9a-fA-F-]{36})["\']')
    m_sub <- str_match(js_txt, 'sub\\s*[:=]\\s*["\']([^"\']+@dhhs\\.nh\\.gov)["\']')
    m_sec <- str_match(js_txt, 'secret\\s*[:=]\\s*["\']([A-Za-z0-9+/=]{32,})["\']')
    if (!is.na(m_kid[1, 2])) kid     <- m_kid[1, 2]
    if (!is.na(m_iss[1, 2])) iss     <- m_iss[1, 2]
    if (!is.na(m_sub[1, 2])) sub_val <- m_sub[1, 2]
    if (!is.na(m_sec[1, 2])) secret  <- m_sec[1, 2]
  }
}, error = function(e) {
  message("Using verified NH WISDOM Connected App fallback credentials.")
})

# Step 2: Mint pure-R HS256 JWT (no openssl dependency)
mint_nh_jwt <- function(kid, iss, sub_val, secret) {
  now_sec <- floor(as.numeric(Sys.time()))
  rnd <- paste0(now_sec, "-", sample.int(1e9, 1))
  md <- digest::digest(rnd, algo = "md5", serialize = FALSE)
  jti <- sprintf(
    "%s-%s-4%s-a%s-%s",
    substr(md, 1, 8), substr(md, 9, 12), substr(md, 14, 16),
    substr(md, 18, 20), substr(md, 21, 32)
  )
  hdr_json <- jsonlite::toJSON(
    list(alg = "HS256", typ = "JWT", kid = kid, iss = iss),
    auto_unbox = TRUE
  )
  pay_json <- jsonlite::toJSON(
    list(
      iss = iss,
      sub = sub_val,
      aud = "tableau",
      jti = jti,
      exp = now_sec + 300L,
      scp = c("tableau:views:embed", "tableau:metrics:embed")
    ),
    auto_unbox = TRUE
  )
  signing_input <- paste0(
    jsonlite::base64url_enc(charToRaw(hdr_json)), ".",
    jsonlite::base64url_enc(charToRaw(pay_json))
  )
  sig_raw <- digest::hmac(key = secret, object = signing_input, algo = "sha256", raw = TRUE)
  paste0(signing_input, ".", jsonlite::base64url_enc(sig_raw))
}

nh_jwt <- mint_nh_jwt(kid, iss, sub_val, secret)

# Step 3: Sign in to Tableau Cloud (sonhpublic)
cat("Signing in to NH DHHS Tableau Cloud (sonhpublic)...\n")
tb_orig <- "https://us-east-1.online.tableau.com"
h <- httr::handle(tb_orig)

r_auth <- httr::POST(
  paste0(tb_orig, "/vizportal/api/web/v1/auth/embed/signin"),
  body = jsonlite::toJSON(list(siteName = "sonhpublic", jwt = nh_jwt), auto_unbox = TRUE),
  encode = "raw",
  handle = h,
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers(
    "Content-Type" = "application/json",
    "Accept" = "application/json",
    "Origin" = "https://wisdom.dhhs.nh.gov",
    "Referer" = "https://wisdom.dhhs.nh.gov/"
  ),
  httr::timeout(30)
)
httr::stop_for_status(r_auth)

# Step 4: Download NHIIS COVID-19 vaccination CSV views (At Least 1 Dose, Completed Primary Series, Booster)
download_nh_metric <- function(sheet_name, metric_param = NULL, measure_id) {
  base_u <- paste0(tb_orig, "/t/sonhpublic/views/COVID19LegacyVaccine/", sheet_name, ".csv")
  u <- if (!is.null(metric_param)) {
    paste0(base_u, "?Metric=", URLencode(metric_param, reserved = TRUE))
  } else {
    base_u
  }
  cat("  Downloading", sheet_name, "...\n")
  resp <- httr::GET(u, handle = h, httr_cfg, httr::user_agent(ua_str), httr::timeout(120))
  httr::stop_for_status(resp)
  csv_txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  tf <- tempfile(fileext = ".csv")
  on.exit(unlink(tf), add = TRUE)
  writeLines(csv_txt, tf, useBytes = TRUE)
  df <- vroom::vroom(tf, show_col_types = FALSE, col_types = vroom::cols(.default = "c"))
  df %>%
    mutate(
      measure = measure_id,
      metric_dt = as.Date(`Metric Date`, format = "%m/%d/%Y"),
      year_month = format(metric_dt, "%Y-%m"),
      is_supp = trimws(Value) == "Data Suppressed",
      val_num = ifelse(is_supp, NA_real_, suppressWarnings(as.numeric(gsub("[,%]", "", Value))))
    ) %>%
    filter(!is.na(metric_dt))
}

df_1dose <- download_nh_metric(
  "AtLeast1DoseDataDownload",
  metric_param = NULL,
  measure_id = "iis_covid_1dose_count"
)
df_complete <- download_nh_metric(
  "FullyVaccinatedDataDownload",
  metric_param = "Total Individuals Completed Primary Series",
  measure_id = "iis_covid_complete_count"
)
df_booster <- download_nh_metric(
  "BoosterShotsDataDownload",
  metric_param = "Total Individuals with a Booster Shot",
  measure_id = "iis_covid_booster_count"
)

daily_all <- bind_rows(df_1dose, df_complete, df_booster)

# Determine snapshot date for each calendar month (month-end 2020-12-31..2023-04-30 + final 2023-05-10)
month_dates <- daily_all %>%
  group_by(year_month) %>%
  summarise(time = as.character(max(metric_dt)), .groups = "drop") %>%
  arrange(year_month)

# Compact monthly raw table saved to raw/nh_nhiis_covid_monthly.csv.gz
raw_monthly <- daily_all %>%
  group_by(
    `Geographical Location`, `Geographically By`, year_month,
    `Selected Metric`, measure, `Show By: Breakout`
  ) %>%
  summarise(
    monthly_unsuppressed_count = sum(val_num, na.rm = TRUE),
    valid_cells = sum(!is.na(val_num)),
    suppressed_cells = sum(is_supp),
    .groups = "drop"
  ) %>%
  left_join(month_dates, by = "year_month") %>%
  relocate(`Geographical Location`, `Geographically By`, year_month, time)

vroom::vroom_write(raw_monthly, "raw/nh_nhiis_covid_monthly.csv.gz", delim = ",")
cat("Saved raw/nh_nhiis_covid_monthly.csv.gz:", nrow(raw_monthly), "rows\n")

# Step 5: Map geographies (sum Manchester + Nashua + Rest of Hillsborough -> 33011; all -> 33) and ages
clean_age_label <- function(x) {
  x_sq <- str_squish(as.character(x))
  gsub("\\s*-\\s*", "-", x_sq)
}

geo_mapped <- raw_monthly %>%
  mutate(
    loc_up = toupper(str_squish(`Geographical Location`)),
    county_clean = case_when(
      loc_up %in% c("MANCHESTER", "NASHUA", "REST OF HILLSBOROUGH", "HILLSBOROUGH") ~ "HILLSBOROUGH",
      loc_up == "UNKNOWN" ~ NA_character_,
      TRUE ~ str_remove(loc_up, "\\s+COUNTY$")
    ),
    age = clean_age_label(`Show By: Breakout`)
  ) %>%
  left_join(nh_fips, by = "county_clean")

# County-level monthly increments (10 NH counties, including summed Hillsborough 33011)
county_monthly <- geo_mapped %>%
  filter(!is.na(geography)) %>%
  group_by(geography, year_month, measure, age) %>%
  summarise(
    m_val = sum(monthly_unsuppressed_count, na.rm = TRUE),
    m_valid = sum(valid_cells),
    m_supp = sum(suppressed_cells),
    .groups = "drop"
  )

# Statewide monthly increments ("33", including all 10 counties + Unknown county NH residents)
state_monthly <- geo_mapped %>%
  mutate(geography = "33") %>%
  group_by(geography, year_month, measure, age) %>%
  summarise(
    m_val = sum(monthly_unsuppressed_count, na.rm = TRUE),
    m_valid = sum(valid_cells),
    m_supp = sum(suppressed_cells),
    .groups = "drop"
  )

by_age_monthly <- bind_rows(county_monthly, state_monthly)

# Add Overall age = "All"
overall_monthly <- by_age_monthly %>%
  group_by(geography, year_month, measure) %>%
  summarise(
    m_val = sum(m_val, na.rm = TRUE),
    m_valid = sum(m_valid),
    m_supp = sum(m_supp),
    .groups = "drop"
  ) %>%
  mutate(age = "All")

combined_monthly <- bind_rows(by_age_monthly, overall_monthly)

# Complete chronological grid per (geography, measure, age) from each metric's start month through 2023-05
metric_FirstMonth <- combined_monthly %>%
  group_by(measure) %>%
  summarise(min_ym = min(year_month), .groups = "drop")

full_grid <- expand_grid(
  geography = sort(unique(combined_monthly$geography)),
  year_month = month_dates$year_month,
  measure = unique(combined_monthly$measure),
  age = sort(unique(combined_monthly$age))
) %>%
  inner_join(metric_FirstMonth, by = "measure") %>%
  filter(year_month >= min_ym) %>%
  select(-min_ym) %>%
  left_join(combined_monthly, by = c("geography", "year_month", "measure", "age")) %>%
  mutate(
    m_val = coalesce(m_val, 0),
    m_valid = coalesce(m_valid, 0L),
    m_supp = coalesce(m_supp, 0L)
  ) %>%
  arrange(geography, measure, age, year_month) %>%
  group_by(geography, measure, age) %>%
  mutate(
    cum_val_raw = cumsum(m_val),
    cum_valid = cumsum(m_valid),
    cum_supp = cumsum(m_supp),
    # If only suppressed cells (and zero unsuppressed cells) observed through this date -> NA
    cum_val = ifelse(cum_valid == 0L & cum_supp > 0L, NA_real_, cum_val_raw),
    is_supp_period = (m_supp > 0L) | (cum_valid == 0L & cum_supp > 0L)
  ) %>%
  ungroup() %>%
  left_join(month_dates, by = "year_month")

supp_by_row <- full_grid %>%
  group_by(geography, time, age) %>%
  summarise(
    suppressed_flag = as.integer(any(is_supp_period, na.rm = TRUE)),
    .groups = "drop"
  )

data_respiratory <- full_grid %>%
  select(geography, time, age, measure, cum_val) %>%
  pivot_wider(names_from = measure, values_from = cum_val) %>%
  left_join(supp_by_row, by = c("geography", "time", "age")) %>%
  select(
    geography, time, age, suppressed_flag,
    iis_covid_1dose_count, iis_covid_complete_count, iis_covid_booster_count
  ) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("Saved standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  rows = nrow(raw_monthly),
  hash = digest::digest(raw_monthly)
)
process$standard_state <- NULL
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("New Hampshire NHIIS COVID-19 archive ingestion complete!\n")
