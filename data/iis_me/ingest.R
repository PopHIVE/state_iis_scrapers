# =============================================================================
# Maine ImmPact Immunization Information System (IIS) Data Ingestion
# Source: Maine CDC ImmPact Immunization Rates Dashboard (Power BI US Gov)
#   rk = 2a9d4d93-f40c-4a47-a7ee-68410148cf40 (16 Counties + State across 19-35m, 4-5y, 13-17y, 19+)
#   https://www.maine.gov/dhhs/mecdc/infectious-disease/immunization/publications/index.shtml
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

# Load Maine FIPS lookup (State = "23", 16 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
me_fips <- all_fips %>%
  filter(state == "ME", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

apim_va <- "https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net"
me_rk   <- "2a9d4d93-f40c-4a47-a7ee-68410148cf40"
ua_str  <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

# =============================================================================
# Maine ImmPact Power BI Routine Coverage (19-35mo, 4-5yr, 13-17yr, 19+)
# =============================================================================
cat("Fetching Maine ImmPact Power BI coverage rates (16 Counties + State)...\n")
me_r <- httr::GET(
  paste0(apim_va, "/public/reports/", me_rk, "/modelsAndExploration?preferReadOnlySession=true"),
  httr_cfg, httr::user_agent(ua_str),
  httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = me_rk),
  httr::timeout(45)
)
httr::stop_for_status(me_r)
me_mid <- jsonlite::fromJSON(httr::content(me_r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$models[[1]]$id

decode_me_dsr <- function(ds, out_names) {
  vd <- ds$ValueDicts
  dm <- ds$PH[[1]]$DM0
  if (is.null(dm) || length(dm) == 0) return(tibble())
  nc <- length(out_names)
  cd <- rep(NA_character_, nc)
  if (!is.null(dm[[1]]$S)) {
    for (is in seq_along(dm[[1]]$S)) if (!is.null(dm[[1]]$S[[is]]$DN)) cd[is] <- dm[[1]]$S[[is]]$DN
  }
  out <- vector("list", nc)
  for (j in seq_len(nc)) out[[j]] <- rep(NA_character_, length(dm))
  prv <- rep(NA_character_, nc)
  for (ri in seq_along(dm)) {
    it <- dm[[ri]]
    if (!is.null(it$M0) && is.null(it$C)) {
      out[[1]][ri] <- as.character(it$M0)
      next
    }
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
  names(out) <- out_names
  as_tibble(out)
}

query_me_cohort <- function(cnt_ent, cnt_col, vax_ent, vax_col, meas_nm, by_county = TRUE) {
  from_l <- list(list(Name = "c", Entity = cnt_ent, Type = 0L), list(Name = "v", Entity = vax_ent, Type = 0L))
  sel_l <- list()
  out_nms <- character()
  if (by_county) {
    sel_l[[length(sel_l) + 1L]] <- list(Column = list(Expression = list(SourceRef = list(Source = "c")), Property = cnt_col), Name = "County")
    out_nms <- c(out_nms, "County")
  }
  if (!is.null(vax_col)) {
    sel_l[[length(sel_l) + 1L]] <- list(Column = list(Expression = list(SourceRef = list(Source = "v")), Property = vax_col), Name = "Vaccine")
    out_nms <- c(out_nms, "Vaccine")
  }
  sel_l[[length(sel_l) + 1L]] <- list(Measure = list(Expression = list(SourceRef = list(Source = "v")), Property = meas_nm), Name = "Pct")
  out_nms <- c(out_nms, "Pct")

  pl <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
        Query = list(Version = 2L, From = from_l, Select = sel_l),
        Binding = list(
          Primary = list(Groupings = list(list(Projections = I(0:(length(sel_l) - 1L))))),
          DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 2000L))),
          Version = 1L
        ), ExecutionMetricsKind = 1L
      )))),
      QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(), modelId = me_mid
  )
  rr <- httr::POST(paste0(apim_va, "/public/reports/querydata?synchronous=true"),
                   body = jsonlite::toJSON(pl, auto_unbox = TRUE), encode = "raw",
                   httr_cfg, httr::user_agent(ua_str),
                   httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                                     "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = me_rk),
                   httr::timeout(45))
  httr::stop_for_status(rr)
  rj <- jsonlite::fromJSON(httr::content(rr, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  df <- decode_me_dsr(rj$results[[1]]$result$data$dsr$DS[[1]], out_nms)
  if (!by_county) df$County <- "MAINE"
  if (is.null(vax_col)) df$Vaccine <- "4313314"
  df
}

raw_me_pbi <- bind_rows(
  query_me_cohort("Count_19_35_2024", "COUNTY", "Vaccine_19_35_2024", "DISPLAY_NAME", "Percentage of 19-35 Months", TRUE) %>% mutate(age = "19-35 Months"),
  query_me_cohort("Count_19_35_2024", "COUNTY", "Vaccine_19_35_2024", "DISPLAY_NAME", "Percentage of 19-35 Months", FALSE) %>% mutate(age = "19-35 Months"),
  query_me_cohort("Count_19_35_2024", "COUNTY", "4313314_2024", NULL, "Percentage Of 4313314", TRUE) %>% mutate(age = "19-35 Months"),
  query_me_cohort("Count_19_35_2024", "COUNTY", "4313314_2024", NULL, "Percentage Of 4313314", FALSE) %>% mutate(age = "19-35 Months"),
  query_me_cohort("count_4_5_2024", "COUNTY", "Vaccine_4_5_2024", "DISPLAY_NAME", "Percentage of 4-5 Years", TRUE) %>% mutate(age = "4-5 Years"),
  query_me_cohort("count_4_5_2024", "COUNTY", "Vaccine_4_5_2024", "DISPLAY_NAME", "Percentage of 4-5 Years", FALSE) %>% mutate(age = "4-5 Years"),
  query_me_cohort("Count_13_17_2024", "COUNTY", "Vaccine_13_17_2024", "DISPLAY_NAME", "Percentage of 13-17 Years", TRUE) %>% mutate(age = "13-17 Years"),
  query_me_cohort("Count_13_17_2024", "COUNTY", "Vaccine_13_17_2024", "DISPLAY_NAME", "Percentage of 13-17 Years", FALSE) %>% mutate(age = "13-17 Years"),
  query_me_cohort("Count_19+_2024_20250114", "County", "Vaccines_19+_2024_20250114", "Vaccine Group", "Percentage Adults 19+", TRUE) %>% mutate(age = "19+ Years"),
  query_me_cohort("Count_19+_2024_20250114", "County", "Vaccines_19+_2024_20250114", "Vaccine Group", "Percentage Adults 19+", FALSE) %>% mutate(age = "19+ Years")
)
vroom::vroom_write(raw_me_pbi, "raw/me_immpact_pbi_2024.csv.gz", delim = ",")

# Maine labels the tetanus/diphtheria/pertussis measure "DTP/aP" in every
# cohort. Per the dashboard definitions
# (https://www.maine.gov/dhhs/mecdc/data-reports/immunization/2024-vaccinations)
# it is DTaP 4 doses for 19-35 months and 4-5 years, Tdap 2 doses for
# 13-17 years and Tdap 1 dose for 19+ years.
tdap_cohorts <- c("13-17 Years", "19+ Years")

map_me_vax <- function(v, age) {
  v_up <- toupper(str_squish(v))
  case_when(
    grepl("4313314", v_up)        ~ "iis_7series_rate",
    v_up == "DTP/AP" & age %in% tdap_cohorts ~ "iis_tdap_rate",
    v_up == "DTP/AP"              ~ "iis_dtap_rate",
    grepl("DTAP", v_up)           ~ "iis_dtap_rate",
    grepl("TDAP|TD", v_up)        ~ "iis_tdap_rate",
    grepl("POLIO|IPV", v_up)      ~ "iis_polio_rate",
    grepl("MMR", v_up)            ~ "iis_mmr_rate",
    grepl("HIB", v_up)            ~ "iis_hib_rate",
    grepl("HEP\\s*B|HEPB", v_up)  ~ "iis_hepb_rate",
    grepl("HEP\\s*A|HEPA", v_up)  ~ "iis_hepa_rate",
    grepl("VAR", v_up)            ~ "iis_varicella_rate",
    grepl("PCV|PNEUMO", v_up)     ~ "iis_pcv_rate",
    grepl("ROTA", v_up)           ~ "iis_rotavirus_rate",
    grepl("HPV", v_up)            ~ "iis_hpv_rate",
    grepl("MENING|MCV|MENACWY", v_up) ~ "iis_meningococcal_rate",
    grepl("ZOSTER|SHING", v_up)   ~ "iis_zoster_rate",
    grepl("FLU|INFLUENZA", v_up)  ~ "iis_flu_rate",
    grepl("COVID", v_up)          ~ "iis_covid_rate",
    grepl("RSV", v_up)            ~ "iis_rsv_rate",
    TRUE ~ NA_character_
  )
}

# Warn instead of silently dropping a vaccine label the map does not know
# (this is how DTP/aP was lost before).
unmapped_vax <- unique(raw_me_pbi$Vaccine[
  !is.na(raw_me_pbi$Vaccine) & is.na(map_me_vax(raw_me_pbi$Vaccine, raw_me_pbi$age))
])
if (length(unmapped_vax) > 0) {
  warning("Maine vaccine labels not mapped to a measure (dropped): ",
          paste(unmapped_vax, collapse = ", "))
}

data_routine <- raw_me_pbi %>%
  mutate(
    county_clean = str_remove_all(toupper(str_squish(County)), "[^A-Z0-9 ]"),
    county_clean = str_remove(county_clean, "\\s+COUNTY$"),
    col = map_me_vax(Vaccine, age),
    val = scale_pct(Pct)
  ) %>%
  left_join(me_fips, by = "county_clean") %>%
  mutate(geography = ifelse(county_clean == "MAINE", "23", geography)) %>%
  filter(!is.na(geography), !is.na(col), !is.na(val)) %>%
  group_by(geography, age, col) %>%
  summarise(val = round(mean(val, na.rm = TRUE), 2), .groups = "drop") %>%
  mutate(time = "2024-12-31") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  relocate(geography, time, age) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_routine),
  hash = digest::digest(data_routine)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Maine ImmPact IIS ingestion complete!\n")
