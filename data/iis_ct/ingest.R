# =============================================================================
# Connecticut DPH / CT WiZ Respiratory Immunization Data Ingestion
# Source: CT DPH Respiratory Viral Disease Surveillance (Socrata + Power BI US Gov)
#   Socrata Weekly Influenza & COVID-19:   https://data.ct.gov/resource/uwzw-z5cm.csv
#   Power BI Active Respiratory Dashboard: rk = ffb7de93-4bc5-4799-a7fa-4e1138a534ac
# Note: CT DPH Annual School Immunization & Exemption Survey datasets (8kid-pp5k,
#   rsry-2bcn) have been separated into schoolvax/schoolvax_ct.
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(jsonlite)
library(readr)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

fetch_socrata_csv <- function(url) {
  r <- httr::GET(url, httr_cfg, httr::user_agent(ua_str), httr::timeout(60))
  httr::stop_for_status(r)
  readr::read_csv(I(httr::content(r, as = "text", encoding = "UTF-8")),
                  col_types = cols(.default = "c"), show_col_types = FALSE)
}

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(gsub("[,%\\s]", "", as.character(x))))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

cat("Fetching Connecticut CT WiZ Respiratory Vaccination data...\n")
raw_soc_resp <- fetch_socrata_csv("https://data.ct.gov/resource/uwzw-z5cm.csv?$limit=50000")
vroom::vroom_write(raw_soc_resp, "raw/ct_resp_socrata_uwzw_z5cm.csv.gz", delim = ",")

soc_resp_long <- raw_soc_resp %>%
  mutate(
    geography = "09",
    time = substr(weekend, 1, 10),
    age = ifelse(toupper(str_squish(agegroup)) %in% c("ALL", "TOTAL"), "All", str_squish(agegroup)),
    slug = case_when(
      grepl("INFLUENZA|FLU", vaccinetype, ignore.case = TRUE) ~ "flu",
      grepl("COVID", vaccinetype, ignore.case = TRUE) ~ "covid",
      grepl("RSV", vaccinetype, ignore.case = TRUE) ~ "rsv",
      TRUE ~ NA_character_
    ),
    pop = suppressWarnings(as.numeric(population)),
    cnt = suppressWarnings(as.numeric(cumcount)),
    pct = scale_pct(cumpercentage)
  ) %>%
  filter(!is.na(slug), grepl("^20[0-9]{2}-[0-9]{2}-[0-9]{2}$", time))

# Active Power BI US Gov CT Respiratory Virus Dashboard (current season age rates + RSV)
apim_va <- "https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net"
ct_rk   <- "ffb7de93-4bc5-4799-a7fa-4e1138a534ac"

pbi_resp_rows <- tryCatch({
  me_r <- httr::GET(
    paste0(apim_va, "/public/reports/", ct_rk, "/modelsAndExploration?preferReadOnlySession=true"),
    httr_cfg, httr::user_agent(ua_str),
    httr::add_headers("Accept" = "application/json", "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = ct_rk),
    httr::timeout(45)
  )
  httr::stop_for_status(me_r)
  ct_mid <- jsonlite::fromJSON(httr::content(me_r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$models[[1]]$id

  q_pbi <- function(ent, cols) {
    sels <- lapply(cols, function(cn) list(Column = list(Expression = list(SourceRef = list(Source = "t")), Property = cn), Name = cn))
    pl <- list(
      version = "1.0.0",
      queries = list(list(
        Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
          Query = list(Version = 2L, From = list(list(Name = "t", Entity = ent, Type = 0L)), Select = sels),
          Binding = list(Primary = list(Groupings = list(list(Projections = I(0:(length(sels) - 1L))))),
                         DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 500L))), Version = 1L),
          ExecutionMetricsKind = 1L
        )))),
        QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
      )),
      cancelQueries = list(), modelId = ct_mid
    )
    rr <- httr::POST(paste0(apim_va, "/public/reports/querydata?synchronous=true"),
                     body = jsonlite::toJSON(pl, auto_unbox = TRUE), encode = "raw",
                     httr_cfg, httr::user_agent(ua_str),
                     httr::add_headers("Accept" = "application/json", "Content-Type" = "application/json;charset=UTF-8",
                                       "Origin" = "https://app.powerbigov.us", "X-PowerBI-ResourceKey" = ct_rk),
                     httr::timeout(45))
    httr::stop_for_status(rr)
    ds <- jsonlite::fromJSON(httr::content(rr, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$results[[1]]$result$data$dsr$DS[[1]]
    vd <- ds$ValueDicts
    dm <- ds$PH[[1]]$DM0
    nc <- length(cols)
    cd <- rep(NA_character_, nc)
    for (is in seq_along(dm[[1]]$S)) if (!is.null(dm[[1]]$S[[is]]$DN)) cd[is] <- dm[[1]]$S[[is]]$DN
    out <- vector("list", nc)
    for (j in seq_len(nc)) out[[j]] <- rep(NA_character_, length(dm))
    prv <- rep(NA_character_, nc)
    for (ri in seq_along(dm)) {
      it <- dm[[ri]]
      if (!is.null(it$G0) && is.null(it$C)) { out[[1]][ri] <- as.character(it$G0); next }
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
    names(out) <- cols
    as_tibble(out)
  }

  flu_wk <- q_pbi("Flu Vax Counts by Week", c("WeekEnd", "Flu Vax Count by Week"))
  max_ms <- max(suppressWarnings(as.numeric(flu_wk$WeekEnd)), na.rm = TRUE)
  cur_dt <- if (is.finite(max_ms) && max_ms > 1e11) as.character(as.Date(as.POSIXct(max_ms / 1000, origin = "1970-01-01", tz = "UTC"))) else format(Sys.Date(), "%Y-%m-01")

  flu_age <- q_pbi("Flu_Age_Cumulative", c("AgeGroup", "CumPercentasPercent")) %>%
    transmute(geography = "09", time = cur_dt, age = ifelse(AgeGroup == "Total", "All", AgeGroup), col = "iis_flu_rate", val = scale_pct(CumPercentasPercent))
  cov_age <- q_pbi("VCA_Age_Cumulative", c("AgeGroup", "CumPercentAsPercent")) %>%
    transmute(geography = "09", time = cur_dt, age = ifelse(AgeGroup == "Total", "All", AgeGroup), col = "iis_covid_rate", val = scale_pct(CumPercentAsPercent))
  rsv_60  <- q_pbi("RSV_Vaccine_60Plus", c("Description", "VaxCount")) %>%
    transmute(geography = "09", time = cur_dt, age = "60+", col = "iis_rsv_count", val = suppressWarnings(as.numeric(VaxCount)))
  rsv_inf <- q_pbi("RSV_Vaccine_Infants", c("VaxCount")) %>%
    transmute(geography = "09", time = cur_dt, age = "Infants", col = "iis_rsv_count", val = suppressWarnings(as.numeric(VaxCount)))

  bind_rows(flu_age, cov_age, rsv_60, rsv_inf)
}, error = function(e) {
  message("Note: CT Power BI supplemental pull skipped: ", e$message)
  tibble()
})

resp_all_long <- bind_rows(
  soc_resp_long %>% filter(!is.na(pct)) %>% transmute(geography, time, age, col = paste0("iis_", slug, "_rate"), val = pct),
  soc_resp_long %>% filter(!is.na(cnt)) %>% transmute(geography, time, age, col = paste0("iis_", slug, "_count"), val = cnt),
  soc_resp_long %>% filter(!is.na(pop)) %>% transmute(geography, time, age, col = paste0("iis_", slug, "_pop"), val = pop),
  pbi_resp_rows %>% filter(!is.na(val))
)

data_resp <- resp_all_long %>%
  group_by(geography, time, age, col) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  resp_rows = nrow(data_resp),
  hash = digest::digest(raw_soc_resp)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Connecticut CT WiZ respiratory ingestion complete!\n")
