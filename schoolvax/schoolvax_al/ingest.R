# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_al -> schoolvax/schoolvax_al)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual school-reported Certificate of Immunization (COI) compliance and medical/religious exemption survey (Kindergarten by county), distinct from population-level ImmPRINT IIS registry data.
# =============================================================================
# Alabama ADPH School Immunization Survey Ingestion
# Source: Alabama Department of Public Health School Immunization Dashboard
#   https://www.alabamapublichealth.gov/immunization/immunization-rates.html
#   Power BI US Gov APIM: https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net
#   rk = 8f78c7b0-f760-4a62-8396-dafce521439a (All 67 Counties + State, 2019-present)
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

# Load Alabama FIPS lookup (State = "01", 67 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
al_fips <- all_fips %>%
  filter(state == "AL", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

apim_va <- "https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net"
al_rk   <- "8f78c7b0-f760-4a62-8396-dafce521439a"
ua_str  <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Fetching Alabama ADPH School Survey Power BI model & conceptual schema...\n")
me_r <- httr::GET(
  paste0(apim_va, "/public/reports/", al_rk, "/modelsAndExploration?preferReadOnlySession=true"),
  httr_cfg, httr::user_agent(ua_str),
  httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = al_rk),
  httr::timeout(45)
)
httr::stop_for_status(me_r)
al_mid <- jsonlite::fromJSON(httr::content(me_r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$models[[1]]$id

cs_r <- httr::GET(
  paste0(apim_va, "/public/reports/", al_rk, "/conceptualschema"),
  httr_cfg, httr::user_agent(ua_str),
  httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = al_rk),
  httr::timeout(45)
)
httr::stop_for_status(cs_r)
cs_j <- jsonlite::fromJSON(httr::content(cs_r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)

county_entities <- list()
for (sch in cs_j$schemas) {
  for (ent in sch$schema$Entities) {
    if (grepl("^20[0-9]{2}-20[0-9]{2}\\s+[Bb]y\\s+County$", ent$Name)) {
      county_entities[[ent$Name]] <- sapply(ent$Properties, `[[`, "Name")
    }
  }
}

query_al_entity <- function(ent_name, prop_names) {
  geo_prop <- prop_names[prop_names %in% c("County", "Jurisdiction")][1]
  find_p <- function(pat) prop_names[grepl(pat, prop_names, ignore.case = TRUE)][1]
  p_enr  <- find_p("#\\s*of\\s*Students")
  p_utd  <- find_p("^#\\s*(Up To Date|UTD)$")
  p_med1 <- find_p("Full\\s*Medical")
  p_med2 <- find_p("Partial\\s*Med")
  p_rel1 <- find_p("Full\\s*Relig")
  p_rel2 <- find_p("Partial\\s*Rel")

  sum_props <- na.omit(c(p_enr, p_utd, p_med1, p_med2, p_rel1, p_rel2))
  out_nms <- c("County", sum_props)
  sel_items <- c(
    list(list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = geo_prop), Name = "County")),
    lapply(sum_props, function(sp) list(
      Aggregation = list(Expression = list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = sp)), Function = 0L),
      Name = sp
    ))
  )

  pl <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
        Query = list(Version = 2L, From = list(list(Name = "t", Entity = ent_name, Type = 0L)), Select = sel_items),
        Binding = list(
          Primary = list(Groupings = list(list(Projections = I(0:(length(sel_items) - 1L))))),
          DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 500L))),
          Version = 1L
        ), ExecutionMetricsKind = 1L
      )))),
      QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(), modelId = al_mid
  )
  rr <- httr::POST(paste0(apim_va, "/public/reports/querydata?synchronous=true"),
                   body = jsonlite::toJSON(pl, auto_unbox = TRUE), encode = "raw",
                   httr_cfg, httr::user_agent(ua_str),
                   httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                                     "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = al_rk),
                   httr::timeout(45))
  httr::stop_for_status(rr)
  ds <- jsonlite::fromJSON(httr::content(rr, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$results[[1]]$result$data$dsr$DS[[1]]
  vd <- ds$ValueDicts
  dm <- ds$PH[[1]]$DM0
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
  df <- as_tibble(out)
  gv <- function(col_nm) if (is.na(col_nm) || !(col_nm %in% names(df))) 0 else coalesce(suppressWarnings(as.numeric(df[[col_nm]])), 0)
  tibble(
    entity = ent_name,
    start_yr = as.integer(substr(ent_name, 1, 4)),
    County = df$County,
    enrollment = gv(p_enr),
    utd_cnt = gv(p_utd),
    med_cnt = gv(p_med1) + gv(p_med2),
    rel_cnt = gv(p_rel1) + gv(p_rel2)
  )
}

raw_al <- bind_rows(lapply(names(county_entities), function(en) query_al_entity(en, county_entities[[en]])))
vroom::vroom_write(raw_al, "raw/al_school_survey_county.csv.gz", delim = ",")
cat("  Extracted AL county rows:", nrow(raw_al), "\n")

co_al <- raw_al %>%
  filter(!is.na(County), nzchar(str_squish(County))) %>%
  mutate(
    cnty_clean = str_remove_all(toupper(str_squish(County)), "[^A-Z0-9 ]"),
    cnty_clean = str_remove(cnty_clean, "\\s+COUNTY$"),
    cnty_clean = case_when(
      cnty_clean %in% c("ST CLAIR", "SAINT CLAIR") ~ "ST CLAIR",
      cnty_clean %in% c("DE KALB", "DEKALB")       ~ "DEKALB",
      TRUE ~ cnty_clean
    ),
    time = sprintf("%04d-09-01", start_yr)
  ) %>%
  left_join(al_fips, by = c("cnty_clean" = "county_clean")) %>%
  filter(!is.na(geography), enrollment > 0) %>%
  group_by(geography, time) %>%
  summarise(
    enrollment = sum(enrollment, na.rm = TRUE),
    schoolvax_all_req_count = sum(utd_cnt, na.rm = TRUE),
    schoolvax_total_exempt_med_count = sum(med_cnt, na.rm = TRUE),
    schoolvax_total_exempt_rel_count = sum(rel_cnt, na.rm = TRUE),
    .groups = "drop"
  )

st_al <- co_al %>%
  mutate(geography = "01") %>%
  group_by(geography, time) %>%
  summarise(across(c(enrollment, starts_with("schoolvax_")), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

data_al <- bind_rows(co_al, st_al) %>%
  mutate(
    age = "K-12 Total",
    schoolvax_all_req_rate          = round(schoolvax_all_req_count / enrollment * 100, 2),
    schoolvax_total_exempt_med_rate = round(schoolvax_total_exempt_med_count / enrollment * 100, 2),
    schoolvax_total_exempt_rel_rate = round(schoolvax_total_exempt_rel_count / enrollment * 100, 2),
    schoolvax_total_exempt_rate     = round((schoolvax_total_exempt_med_count + schoolvax_total_exempt_rel_count) / enrollment * 100, 2)
  ) %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time)

vroom::vroom_write(data_al, "standard/data.csv.gz", delim = ",")
cat("Saved AL standard/data.csv.gz:", nrow(data_al), "rows x", ncol(data_al), "cols\n")

raw_state <- list(
  rows = nrow(raw_al),
  hash = digest::digest(raw_al)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Alabama ADPH School Survey ingestion complete!\n")
