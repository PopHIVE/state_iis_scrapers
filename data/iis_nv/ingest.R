# =============================================================================
# Nevada NV WebIZ & NVHA Immunization Data Ingestion
# Source 1: NVHA Health Profiles Dashboard (Power BI US Gov — Child 7-Series & COVID-19)
#   rk = 16411f1b-a4dd-4fef-8e68-9b3091fb7e78 (17 Counties, 2021-present)
# Source 2: NVHA Respiratory Virus Surveillance Dashboard (Power BI US Gov — Flu & RSV)
#   rk = fb4d3910-4b22-40e3-977e-d89cafd736b6 (17 Counties + State, 2018-present)
# Source 3: Nevada State Immunization Program (NSIP) Vaccine Landscape Report 2023,
#   Table 18 (statewide coverage by age 24 months from NV WebIZ, 2019-2021),
#   transcribed in raw/nv_landscape_2023_table18.csv.gz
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

# Load Nevada FIPS lookup (State = "32", 16 counties + Carson City = 17)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nv_fips <- all_fips %>%
  filter(state == "NV", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

map_nv_county <- function(x) {
  c_up <- str_remove_all(toupper(str_squish(as.character(x))), "[^A-Z0-9 ]")
  c_up <- str_remove(c_up, "\\s+COUNTY$")
  case_when(
    c_up %in% c("CARSON", "CARSON CITY") ~ "CARSON CITY",
    c_up %in% c("NEVADA", "STATE", "STATEWIDE", "TOTAL") ~ "STATE_NV",
    TRUE ~ c_up
  )
}

apim_ia <- "https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net"
ua_str  <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

get_nv_mid <- function(rk) {
  r <- httr::GET(
    paste0(apim_ia, "/public/reports/", rk, "/modelsAndExploration?preferReadOnlySession=true"),
    httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = rk),
    httr::timeout(45)
  )
  httr::stop_for_status(r)
  jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$models[[1]]$id
}

query_nv_pbi <- function(rk, mid, entity_nm, grp_cols, agg_specs = list(), where_list = NULL) {
  out_nms <- c(grp_cols, names(agg_specs))
  sel_items <- c(
    lapply(grp_cols, function(gc) list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = gc), Name = gc)),
    lapply(names(agg_specs), function(an) list(
      Aggregation = list(Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = an)), Function = as.integer(agg_specs[[an]])),
      Name = an
    ))
  )
  q_obj <- list(Version = 2L, From = list(list(Name = "t", Entity = entity_nm, Type = 0L)), Select = sel_items)
  if (!is.null(where_list)) q_obj$Where <- where_list

  pl <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
        Query = q_obj,
        Binding = list(
          Primary = list(Groupings = list(list(Projections = I(0:(length(sel_items) - 1L))))),
          DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 30000L))),
          Version = 1L
        ), ExecutionMetricsKind = 1L
      )))),
      QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(), modelId = mid
  )
  rr <- httr::POST(paste0(apim_ia, "/public/reports/querydata?synchronous=true"),
                   body = jsonlite::toJSON(pl, auto_unbox = TRUE), encode = "raw",
                   httr_cfg, httr::user_agent(ua_str),
                   httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                                     "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = rk),
                   httr::timeout(60))
  httr::stop_for_status(rr)
  ds <- jsonlite::fromJSON(httr::content(rr, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$results[[1]]$result$data$dsr$DS[[1]]
  vd <- ds$ValueDicts
  dm <- ds$PH[[1]]$DM0
  if (is.null(dm) || length(dm) == 0) return(tibble())
  nc <- length(out_nms)
  cd <- rep(NA_character_, nc)
  for (is in seq_along(dm[[1]]$S)) if (!is.null(dm[[1]]$S[[is]]$DN)) cd[is] <- dm[[1]]$S[[is]]$DN
  out <- vector("list", nc)
  for (j in seq_len(nc)) out[[j]] <- rep(NA_character_, length(dm))
  prv <- rep(NA_character_, nc)
  for (ri in seq_along(dm)) {
    it <- dm[[ri]]
    cv <- it$C
    rm <- if (is.null(it$R)) 0L else as.integer(it$R)
    om <- if (is.null(it[["\u00d8"]])) 0L else as.integer(it[["\u00d8"]])
    cr <- rep(NA_character_, nc); ci <- 1L
    for (cj in seq_len(nc)) {
      bp <- cj - 1L
      if (bitwAnd(bitwShiftR(om, bp), 1L) == 1L) v <- NA_character_
      else if (bitwAnd(bitwShiftR(rm, bp), 1L) == 1L) v <- prv[cj]
      else {
        rv <- cv[[ci]]; ci <- ci + 1L; dn <- cd[cj]
        v <- if (!is.na(dn) && !is.null(vd[[dn]]) && is.numeric(rv)) as.character(vd[[dn]][[as.integer(rv) + 1L]]) else as.character(rv)
      }
      cr[cj] <- v; out[[cj]][ri] <- v
    }
    prv <- cr
  }
  names(out) <- out_nms
  as_tibble(out)
}

# =============================================================================
# PART 1: NV Health Profiles — Child 7-Vaccine Series (17 Counties + State)
# =============================================================================
cat("Fetching Nevada NV WebIZ Child 7-Vaccine Series & COVID-19 County Rates...\n")
rk_prof <- "16411f1b-a4dd-4fef-8e68-9b3091fb7e78"
mid_prof <- get_nv_mid(rk_prof)

where_vax <- list(list(Condition = list(In = list(
  Expressions = list(list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = "Group"))),
  Values = list(list(list(Literal = list(Value = "'Vaccinations (percent)'"))))
))))

raw_prof <- query_nv_pbi(
  rk_prof, mid_prof, "Health Indicators",
  c("Category", "Publishing Year", "Region Type", "District/State", "Value"),
  list(), where_vax
)
vroom::vroom_write(raw_prof, "raw/nv_health_profiles_vax.csv.gz", delim = ",")

routine_co <- raw_prof %>%
  filter(Category == "Child 7 Series", `Region Type` %in% c("County", "State")) %>%
  mutate(
    cnty_lookup = map_nv_county(`District/State`),
    time = sprintf("%s-01-01", str_squish(`Publishing Year`)),
    age = "19-35 Months",
    iis_7series_rate = round(suppressWarnings(as.numeric(Value)), 2)
  ) %>%
  left_join(nv_fips, by = c("cnty_lookup" = "county_clean")) %>%
  mutate(geography = ifelse(cnty_lookup == "STATE_NV" | `Region Type` == "State", "32", geography)) %>%
  filter(!is.na(geography), !is.na(iis_7series_rate)) %>%
  group_by(geography, time, age) %>%
  summarise(iis_7series_rate = round(mean(iis_7series_rate, na.rm = TRUE), 2), .groups = "drop")

if (!any(routine_co$geography == "32")) {
  routine_st <- routine_co %>%
    group_by(time, age) %>%
    summarise(iis_7series_rate = round(mean(iis_7series_rate, na.rm = TRUE), 2), .groups = "drop") %>%
    mutate(geography = "32")
  routine_co <- bind_rows(routine_co, routine_st)
}
data_routine <- routine_co %>% relocate(geography, time, age) %>% arrange(geography, time)
vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: NV Respiratory Surveillance (Flu & RSV County Trackers + COVID-19)
# =============================================================================
cat("Fetching Nevada NV WebIZ Flu & RSV County Trackers...\n")
rk_resp <- "fb4d3910-4b22-40e3-977e-d89cafd736b6"
mid_resp <- get_nv_mid(rk_resp)

raw_flu <- query_nv_pbi(rk_resp, mid_resp, "County Tracker", c("Year", "County"),
                        list(`Number of People Vaccinated` = 0L, Population = 4L))
raw_rsv <- query_nv_pbi(rk_resp, mid_resp, "County Tracker RSV", c("Year", "County"),
                        list(`Cumulative vax County` = 0L, `RSV year state pop` = 4L))

vroom::vroom_write(raw_flu, "raw/nv_flu_county_tracker.csv.gz", delim = ",")
vroom::vroom_write(raw_rsv, "raw/nv_rsv_county_tracker.csv.gz", delim = ",")

flu_co <- raw_flu %>%
  mutate(
    cnty_lookup = map_nv_county(County),
    start_yr = suppressWarnings(as.integer(substr(Year, 1, 4))),
    time = sprintf("%04d-10-01", start_yr),
    cnt = suppressWarnings(as.numeric(`Number of People Vaccinated`)),
    pop = suppressWarnings(as.numeric(Population))
  ) %>%
  left_join(nv_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(cnt)) %>%
  group_by(geography, time) %>%
  summarise(cnt = sum(cnt, na.rm = TRUE), pop = max(pop, na.rm = TRUE), .groups = "drop")

flu_st <- flu_co %>%
  mutate(geography = "32") %>%
  group_by(geography, time) %>%
  summarise(cnt = sum(cnt, na.rm = TRUE), pop = sum(pop[is.finite(pop)], na.rm = TRUE), .groups = "drop")

flu_both <- bind_rows(flu_co, flu_st) %>%
  mutate(
    iis_flu_count = cnt,
    iis_flu_pop   = ifelse(is.finite(pop) & pop > 0, pop, NA_real_),
    iis_flu_rate  = ifelse(!is.na(iis_flu_pop) & iis_flu_pop > 0, round(cnt / iis_flu_pop * 100, 2), NA_real_)
  ) %>%
  select(geography, time, iis_flu_rate, iis_flu_count, iis_flu_pop)

rsv_co <- raw_rsv %>%
  mutate(
    cnty_lookup = map_nv_county(County),
    start_yr = suppressWarnings(as.integer(substr(Year, 1, 4))),
    time = sprintf("%04d-10-01", start_yr),
    cnt = suppressWarnings(as.numeric(`Cumulative vax County`))
  ) %>%
  left_join(nv_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(start_yr), !is.na(cnt)) %>%
  group_by(geography, time) %>%
  summarise(iis_rsv_count = sum(cnt, na.rm = TRUE), .groups = "drop")

rsv_st <- rsv_co %>%
  mutate(geography = "32") %>%
  group_by(geography, time) %>%
  summarise(iis_rsv_count = sum(iis_rsv_count, na.rm = TRUE), .groups = "drop")

cov_prof <- raw_prof %>%
  filter(Category == "COVID-19", `Region Type` %in% c("County", "State")) %>%
  mutate(
    cnty_lookup = map_nv_county(`District/State`),
    time = sprintf("%s-10-01", str_squish(`Publishing Year`)),
    iis_covid_rate = round(suppressWarnings(as.numeric(Value)), 2)
  ) %>%
  left_join(nv_fips, by = c("cnty_lookup" = "county_clean")) %>%
  mutate(geography = ifelse(cnty_lookup == "STATE_NV" | `Region Type` == "State", "32", geography)) %>%
  filter(!is.na(geography), !is.na(iis_covid_rate)) %>%
  group_by(geography, time) %>%
  summarise(iis_covid_rate = round(mean(iis_covid_rate, na.rm = TRUE), 2), .groups = "drop")

data_resp <- flu_both %>%
  full_join(bind_rows(rsv_co, rsv_st), by = c("geography", "time")) %>%
  full_join(cov_prof, by = c("geography", "time")) %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(data_routine, data_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
# =============================================================================
# PART 3: NSIP Vaccine Landscape Report 2023, Table 18 (by age 24 months)
# =============================================================================
# One-time report: statewide coverage by age 24 months from NV WebIZ for
# analysis years 2019-2021, by vaccine and dose. The table is an image in the
# PDF, so its values are transcribed in raw/nv_landscape_2023_table18.csv.gz.
# 2021 denominators were State Demographer projections at publication.
landscape_path <- "raw/nv_landscape_2023_table18.csv.gz"
landscape_raw_state <- unname(tools::md5sum(landscape_path))
if (!identical(process$landscape_raw_state, landscape_raw_state)) {
  t18_map <- c(
    "DTaP|>=3 doses" = "iis_dtap_3dose_rate",
    "DTaP|>=4 doses" = "iis_dtap_rate",
    "PolioVirus|>=3 doses" = "iis_polio_rate",
    "MMR|>=1 dose" = "iis_mmr_rate",
    "Hib|Primary Series" = "iis_hib_primary_rate",
    "Hib|Full Series" = "iis_hib_rate",
    "VAR|>=1 dose" = "iis_varicella_rate",
    "PCV|>=3 doses" = "iis_pcv_3dose_rate",
    "PCV|>=4 doses" = "iis_pcv_rate",
    "Hep A|>=1 dose" = "iis_hepa_rate",
    "Combined 7-Series|" = "iis_7series_rate"
  )
  t18 <- vroom::vroom(landscape_path, col_types = vroom::cols(.default = "c"),
                      show_col_types = FALSE, altrep = FALSE) %>%
    mutate(key = paste0(vaccine, "|", ifelse(is.na(dose), "", dose)),
           col = unname(t18_map[key]))
  if (anyNA(t18$col)) warning("NV Table 18: unmapped rows: ", paste(unique(t18$key[is.na(t18$col)]), collapse = "; "))
  data_24mo <- t18 %>%
    filter(!is.na(col)) %>%
    transmute(geography = "32", time = paste0(analysis_year, "-12-31"), age = "24 Months",
              col, val = as.numeric(rate)) %>%
    pivot_wider(names_from = col, values_from = val) %>%
    arrange(time)
  vroom::vroom_write(data_24mo, "standard/data_childhood_24mo.csv.gz", delim = ",")
  cat("  Saved standard/data_childhood_24mo.csv.gz:", nrow(data_24mo), "rows x", ncol(data_24mo), "cols\n")
  process$landscape_raw_state <- landscape_raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Nevada NV WebIZ ingestion complete!\n")
