# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_nv -> schoolvax/schoolvax_nv)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual Nevada School Health & Immunization Survey across Kindergarten, 7th Grade, and 12th Grade (17 Counties + State), distinct from population-level NV WebIZ registry surveillance.
# =============================================================================
# Nevada Annual School Immunization Survey Ingestion
# Source: NVHA School Health & Immunization Dashboard (Power BI US Gov)
#   https://www.nvha.nv.gov/working-together/office-of-analytics/children-and-families/
#   APIM: https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net
#   rk = d92f1b0e-f3ae-4a46-ab2b-01db6a5098c5 (17 Counties + State, K / 7th / 12th, 2022-present)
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

cat("Fetching Nevada School Immunizations Power BI data (17 Counties + State)...\n")
rk_sch <- "d92f1b0e-f3ae-4a46-ab2b-01db6a5098c5"
mid_sch <- get_nv_mid(rk_sch)

kg_aggs <- list(Total_Students = 0L, Medical_Exemption_Total = 0L, Religious_Exemption_Total = 0L,
                Dtap_Total = 0L, IPV_Total = 0L, HepB_Total = 0L, HepA_Total = 0L, MMR_Total = 0L, Var_Total = 0L)
raw_kg <- query_nv_pbi(rk_sch, mid_sch, "Kindergarten_vax", c("SchoolYear", "Stratum", "County"), kg_aggs)

g712_aggs <- list(Total_Students = 0L, Medical_Exemption_Total = 0L, Religious_Exemption_Total = 0L,
                  MenACWY_Total = 0L, Var_Total = 0L, Tdap_Total = 0L, MMR_Total = 0L, HepA_Total = 0L)
raw_g712 <- query_nv_pbi(rk_sch, mid_sch, "Seventh_12th_vax", c("SchoolYear", "Stratum", "Grade", "County"), g712_aggs)

vroom::vroom_write(raw_kg,   "raw/nv_kindergarten_vax.csv.gz", delim = ",")
vroom::vroom_write(raw_g712, "raw/nv_seventh_12th_vax.csv.gz", delim = ",")

kg_co <- raw_kg %>%
  filter(toupper(str_squish(Stratum)) == "COUNTYWIDE") %>%
  mutate(
    cnty_lookup = map_nv_county(County),
    time = sprintf("%s-09-01", substr(SchoolYear, 1, 4)),
    age = "Kindergarten",
    across(names(kg_aggs), ~ suppressWarnings(as.numeric(.x)))
  ) %>%
  left_join(nv_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(Total_Students), Total_Students > 0) %>%
  transmute(
    geography, time, age,
    enrollment = Total_Students,
    schoolvax_dtap_count = Dtap_Total,
    schoolvax_polio_count = IPV_Total,
    schoolvax_mmr_count = MMR_Total,
    schoolvax_hepb_count = HepB_Total,
    schoolvax_hepa_count = HepA_Total,
    schoolvax_varicella_count = Var_Total,
    schoolvax_tdap_count = NA_real_,
    schoolvax_meningococcal_count = NA_real_,
    schoolvax_total_exempt_med_count = Medical_Exemption_Total,
    schoolvax_total_exempt_rel_count = Religious_Exemption_Total
  )

g712_co <- raw_g712 %>%
  filter(toupper(str_squish(Stratum)) == "COUNTYWIDE") %>%
  mutate(
    cnty_lookup = map_nv_county(County),
    time = sprintf("%s-09-01", substr(SchoolYear, 1, 4)),
    age = case_when(
      grepl("7", Grade)  ~ "Grade 7",
      grepl("12", Grade) ~ "Grade 12",
      TRUE ~ str_squish(Grade)
    ),
    across(names(g712_aggs), ~ suppressWarnings(as.numeric(.x)))
  ) %>%
  left_join(nv_fips, by = c("cnty_lookup" = "county_clean")) %>%
  filter(!is.na(geography), !is.na(Total_Students), Total_Students > 0) %>%
  transmute(
    geography, time, age,
    enrollment = Total_Students,
    schoolvax_dtap_count = NA_real_,
    schoolvax_polio_count = NA_real_,
    schoolvax_mmr_count = MMR_Total,
    schoolvax_hepb_count = NA_real_,
    schoolvax_hepa_count = HepA_Total,
    schoolvax_varicella_count = Var_Total,
    schoolvax_tdap_count = Tdap_Total,
    schoolvax_meningococcal_count = MenACWY_Total,
    schoolvax_total_exempt_med_count = Medical_Exemption_Total,
    schoolvax_total_exempt_rel_count = Religious_Exemption_Total
  )

sch_co_all <- bind_rows(kg_co, g712_co) %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = sum(enrollment, na.rm = TRUE),
    across(ends_with("_count"), ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)),
    .groups = "drop"
  )

sch_st_all <- sch_co_all %>%
  mutate(geography = "32") %>%
  group_by(geography, time, age) %>%
  summarise(
    enrollment = sum(enrollment, na.rm = TRUE),
    across(ends_with("_count"), ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)),
    .groups = "drop"
  )

data_school <- bind_rows(sch_co_all, sch_st_all) %>%
  mutate(
    schoolvax_dtap_rate          = ifelse(!is.na(schoolvax_dtap_count) & enrollment > 0, round(schoolvax_dtap_count / enrollment * 100, 2), NA_real_),
    schoolvax_polio_rate         = ifelse(!is.na(schoolvax_polio_count) & enrollment > 0, round(schoolvax_polio_count / enrollment * 100, 2), NA_real_),
    schoolvax_mmr_rate           = ifelse(!is.na(schoolvax_mmr_count) & enrollment > 0, round(schoolvax_mmr_count / enrollment * 100, 2), NA_real_),
    schoolvax_hepb_rate          = ifelse(!is.na(schoolvax_hepb_count) & enrollment > 0, round(schoolvax_hepb_count / enrollment * 100, 2), NA_real_),
    schoolvax_hepa_rate          = ifelse(!is.na(schoolvax_hepa_count) & enrollment > 0, round(schoolvax_hepa_count / enrollment * 100, 2), NA_real_),
    schoolvax_varicella_rate     = ifelse(!is.na(schoolvax_varicella_count) & enrollment > 0, round(schoolvax_varicella_count / enrollment * 100, 2), NA_real_),
    schoolvax_tdap_rate          = ifelse(!is.na(schoolvax_tdap_count) & enrollment > 0, round(schoolvax_tdap_count / enrollment * 100, 2), NA_real_),
    schoolvax_meningococcal_rate = ifelse(!is.na(schoolvax_meningococcal_count) & enrollment > 0, round(schoolvax_meningococcal_count / enrollment * 100, 2), NA_real_),
    schoolvax_total_exempt_med_rate = ifelse(!is.na(schoolvax_total_exempt_med_count) & enrollment > 0, round(schoolvax_total_exempt_med_count / enrollment * 100, 2), NA_real_),
    schoolvax_total_exempt_rel_rate = ifelse(!is.na(schoolvax_total_exempt_rel_count) & enrollment > 0, round(schoolvax_total_exempt_rel_count / enrollment * 100, 2), NA_real_),
    schoolvax_total_exempt_rate     = ifelse(enrollment > 0, round((coalesce(schoolvax_total_exempt_med_count, 0) + coalesce(schoolvax_total_exempt_rel_count, 0)) / enrollment * 100, 2), NA_real_)
  ) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_school, "standard/data.csv.gz", delim = ",")
cat("  Saved standard/data.csv.gz:", nrow(data_school), "rows x", ncol(data_school), "cols\n")

raw_state <- list(
  rows = nrow(data_school),
  hash = digest::digest(data_school)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Nevada School Immunization Survey ingestion complete!\n")
