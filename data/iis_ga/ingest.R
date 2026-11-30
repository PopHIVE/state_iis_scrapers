# =============================================================================
# Georgia GRITS & GDPH Immunization Data Ingestion
# Source 1: Georgia Registry of Immunization Transactions and Services (GRITS)
#   Annual Child (19-35 Months) & Adolescent (13-17 Years) County HTML Reports (2018-present)
#   https://immunizationstudyreports.s3.us-east-1.amazonaws.com/Child+Report/Child+Immunization+Report+2025.html
#   https://immunizationstudyreports.s3.us-east-1.amazonaws.com/Adolescent+Report/Adolescent+Immunization+Report+2025.html
# Source 2: Georgia DPH COVID-19 Vaccination County FeatureServer (ArcGIS)
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(xml2)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Georgia FIPS lookup (State = "13", 159 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
ga_fips <- all_fips %>%
  filter(state == "GA", nchar(geography) == 5) %>%
  mutate(
    county_key = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9]")
  ) %>%
  select(geography, county_key)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

parse_num <- function(x) suppressWarnings(as.numeric(gsub("[,%\\s*]", "", as.character(x))))

extract_ga_county_dt <- function(url) {
  r <- tryCatch(httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(90)), error = function(e) NULL)
  if (is.null(r) || httr::status_code(r) != 200) return(NULL)
  html_txt <- httr::content(r, as = "text", encoding = "UTF-8")
  # Locate the script json blocks
  m_all <- str_match_all(html_txt, '<script type="application/json" data-for="htmlwidget-[^"]+">(.*?)</script>')[[1]]
  if (nrow(m_all) == 0) return(NULL)

  for (i in seq_len(nrow(m_all))) {
    js_str <- m_all[i, 2]
    if (!grepl("by County", js_str, ignore.case = TRUE)) next
    wj <- tryCatch(jsonlite::fromJSON(js_str, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(wj) || is.null(wj$x$data)) next
    cap <- paste(unlist(wj$x$caption), collapse = " ")
    if (!grepl("by County", cap, ignore.case = TRUE)) next

    cols_list <- wj$x$data
    ths <- character()
    if (!is.null(wj$x$container)) {
      th_nodes <- xml2::xml_find_all(xml2::read_html(wj$x$container), "//th")
      ths <- str_squish(xml2::xml_text(th_nodes))
    }
    if (length(ths) == length(cols_list)) {
      col_nms <- ths
    } else if (length(ths) + 1L == length(cols_list)) {
      col_nms <- c("row_id", ths)
    } else {
      col_nms <- paste0("V", seq_along(cols_list))
    }
    col_nms[!nzchar(col_nms)] <- paste0("blank_", which(!nzchar(col_nms)))
    col_nms <- make.unique(col_nms)

    df_cols <- lapply(cols_list, function(cl) sapply(cl, function(v) ifelse(is.null(v), NA_character_, as.character(v))))
    names(df_cols) <- col_nms
    return(as_tibble(df_cols))
  }
  NULL
}

# =============================================================================
# PART 1: GRITS Child (19-35m) & Adolescent (13-17y) County Reports (2020-present)
# =============================================================================
cat("Fetching Georgia GRITS Child & Adolescent County Reports from S3...\n")
cur_yr <- as.integer(format(Sys.Date(), "%Y"))
target_yrs <- 2020:cur_yr

child_raw_list <- list()
adol_raw_list  <- list()

for (yr in target_yrs) {
  u_ch <- sprintf("https://immunizationstudyreports.s3.us-east-1.amazonaws.com/Child+Report/Child+Immunization+Report+%d.html", yr)
  df_c <- extract_ga_county_dt(u_ch)
  if (!is.null(df_c) && nrow(df_c) > 0) {
    df_c$report_year <- as.character(yr)
    child_raw_list[[as.character(yr)]] <- df_c
    cat("  Parsed Child", yr, "->", nrow(df_c), "rows\n")
  }

  u_ad <- sprintf("https://immunizationstudyreports.s3.us-east-1.amazonaws.com/Adolescent+Report/Adolescent+Immunization+Report+%d.html", yr)
  df_a <- extract_ga_county_dt(u_ad)
  if (!is.null(df_a) && nrow(df_a) > 0) {
    df_a$report_year <- as.character(yr)
    adol_raw_list[[as.character(yr)]] <- df_a
    cat("  Parsed Adolescent", yr, "->", nrow(df_a), "rows\n")
  }
}

raw_child <- bind_rows(child_raw_list)
raw_adol  <- bind_rows(adol_raw_list)
vroom::vroom_write(raw_child, "raw/ga_grits_child_county.csv.gz", delim = ",")
vroom::vroom_write(raw_adol,  "raw/ga_grits_adolescent_county.csv.gz", delim = ",")

map_ga_geo <- function(df) {
  df %>%
    mutate(
      c_up = toupper(str_squish(County)),
      county_key = str_remove_all(str_remove(c_up, "\\s+COUNTY$"), "[^A-Z0-9]")
    ) %>%
    left_join(ga_fips, by = "county_key") %>%
    mutate(
      geography = ifelse(c_up %in% c("GEORGIA", "TOTAL", "STATE", "STATEWIDE", "GEORGIA TOTAL") |
                           grepl("^TOTAL|^GEORGIA", c_up), "13", geography)
    ) %>%
    filter(!is.na(geography))
}

child_clean <- map_ga_geo(raw_child) %>%
  transmute(
    geography,
    time = sprintf("%s-01-01", report_year),
    age = "19-35 Months",
    iis_pop = parse_num(`Total by County`),
    iis_7series_rate = parse_num(`7-Vaccine Series`),
    iis_dtap_rate = parse_num(DTaP),
    iis_polio_rate = parse_num(IPV),
    iis_mmr_rate = parse_num(MMR),
    iis_hib_rate = parse_num(HiB),
    iis_hepb_rate = parse_num(HepB),
    iis_varicella_rate = parse_num(Var),
    iis_pcv_rate = parse_num(PCV),
    iis_hepa_rate = parse_num(HepA),
    iis_rotavirus_rate = parse_num(Rota)
  )

# Compute Georgia statewide row if not present in County table
if (!any(child_clean$geography == "13")) {
  child_st <- child_clean %>%
    group_by(time, age) %>%
    summarise(
      across(ends_with("_rate"), ~ round(weighted.mean(.x, coalesce(iis_pop, 1), na.rm = TRUE), 1)),
      iis_pop = sum(iis_pop, na.rm = TRUE),
      .groups = "drop"
    ) %>% mutate(geography = "13")
  child_clean <- bind_rows(child_clean, child_st)
}

adol_clean <- map_ga_geo(raw_adol) %>%
  transmute(
    geography,
    time = sprintf("%s-01-01", report_year),
    age = "13-17 Years",
    iis_pop = parse_num(`Total by County`),
    iis_adol_series_rate = parse_num(`Adolescent Series`),
    iis_tdap_rate = parse_num(Tdap),
    iis_polio_rate = parse_num(IPV),
    iis_mmr_rate = parse_num(MMR),
    iis_hepb_rate = parse_num(HepB),
    iis_varicella_rate = parse_num(Var),
    iis_meningococcal_rate = parse_num(MenACWY),
    iis_hpv_rate = parse_num(HPV),
    iis_hepa_rate = parse_num(HepA)
  )

if (!any(adol_clean$geography == "13")) {
  adol_st <- adol_clean %>%
    group_by(time, age) %>%
    summarise(
      across(ends_with("_rate"), ~ round(weighted.mean(.x, coalesce(iis_pop, 1), na.rm = TRUE), 1)),
      iis_pop = sum(iis_pop, na.rm = TRUE),
      .groups = "drop"
    ) %>% mutate(geography = "13")
  adol_clean <- bind_rows(adol_clean, adol_st)
}

data_routine <- bind_rows(child_clean, adol_clean) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ if (all(is.na(.x))) NA_real_ else first(na.omit(.x))), .groups = "drop") %>%
  relocate(geography, time, age, iis_pop) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: Georgia DPH COVID-19 County FeatureServer (159 Counties + State)
# =============================================================================
cat("Fetching Georgia DPH COVID-19 Vaccination County FeatureServer...\n")
tryCatch({
  srch <- jsonlite::fromJSON(httr::content(httr::GET(
    "https://www.arcgis.com/sharing/rest/search?q=title%3A%22vax_dash_v5a_public%22&f=json",
    httr_cfg, httr::user_agent(ua_str), httr::timeout(30)
  ), as = "text", encoding = "UTF-8"))
  fs_base <- srch$results$url[1]
  if (!is.na(fs_base) && nzchar(fs_base)) {
    q_r <- httr::GET(
      paste0(fs_base, "/0/query"),
      query = list(where = "1=1", outFields = "COUNTY_ID,COUNTY_NAME,PERSONVAX,PCTVAX,PERSONCVAX,PCTCVAX", returnGeometry = "false", f = "json"),
      httr_cfg, httr::user_agent(ua_str), httr::timeout(45)
    )
    httr::stop_for_status(q_r)
    qj <- jsonlite::fromJSON(httr::content(q_r, as = "text", encoding = "UTF-8"), flatten = TRUE)
    raw_ga_cov <- as_tibble(qj$features)
    names(raw_ga_cov) <- str_remove(names(raw_ga_cov), "^attributes\\.")
    vroom::vroom_write(raw_ga_cov, "raw/ga_covid_county_arcgis.csv.gz", delim = ",")

    cov_co <- raw_ga_cov %>%
      mutate(geography = as.character(COUNTY_ID)) %>%
      filter(geography %in% ga_fips$geography) %>%
      transmute(
        geography,
        time = "2024-05-01",
        iis_covid_count = suppressWarnings(as.numeric(PERSONCVAX)),
        iis_covid_rate  = round(suppressWarnings(as.numeric(PCTCVAX)), 2)
      )
    cov_st <- tibble(
      geography = "13",
      time = "2024-05-01",
      iis_covid_count = sum(cov_co$iis_covid_count, na.rm = TRUE),
      iis_covid_rate  = round(mean(cov_co$iis_covid_rate, na.rm = TRUE), 2)
    )
    data_resp <- bind_rows(cov_co, cov_st) %>% arrange(geography, time)
    vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
    cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")
  }
}, error = function(e) {
  message("Note: GA ArcGIS COVID layer skipped: ", e$message)
})

raw_state <- list(
  routine_rows = nrow(data_routine),
  hash = digest::digest(data_routine)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Georgia GRITS ingestion complete!\n")
