# =============================================================================
# New Mexico NMSIIS Immunization Data Ingestion
# Source: New Mexico Department of Health Immunization Program NMSIIS Data Reports (.pdf)
#   https://www.nmhealth.org/about/phd/idb/imp/data/
#   1. NMSIIS 0-18 Years 4:3:1:3:3:1:4 Series Coverage by County (2015-present)
#   2. NMSIIS 0-18 Years Influenza Coverage by County (2015-present)
#   3. NMSIIS Measles (MMR) 1-dose & 2-dose Coverage by County and Age
#      (Power BI, https://www.nmhealth.org/about/phd/idb/imp/imdas/)
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(pdftools)
library(xml2)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load New Mexico FIPS lookup (State = "35", 33 counties; normalize Dona Ana)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
nm_fips <- all_fips %>%
  filter(state == "NM", nchar(geography) == 5) %>%
  mutate(
    county_clean = iconv(geography_name, to = "ASCII//TRANSLIT") %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_remove_all("[^A-Z0-9 ]") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

# Verified NMDOH NMSIIS report IDs + dynamic discovery from /about/phd/idb/imp/data/
series7_rpts <- c(
  "2015" = "2586", "2016" = "2585", "2017" = "2584", "2018" = "2583", "2019" = "2582",
  "2020" = "2581", "2021" = "2580", "2022" = "2736", "2023" = "2850", "2024" = "2976"
)
flu_rpts <- c(
  "2015" = "2593", "2016" = "2592", "2017" = "2591", "2018" = "2590", "2019" = "2589",
  "2020" = "2588", "2021" = "2587", "2022" = "2737", "2023" = "2851", "2024" = "2975"
)

# Dynamically discover any newer NMSIIS report IDs (2025+) posted on NMDOH /imp/data/
tryCatch({
  idx_r <- httr::GET("https://www.nmhealth.org/about/phd/idb/imp/data/", httr_cfg, httr::user_agent(ua_str), httr::timeout(30))
  if (httr::status_code(idx_r) == 200) {
    doc <- xml2::read_html(httr::content(idx_r, as = "text", encoding = "UTF-8"))
    a_nodes <- xml2::xml_find_all(doc, "//a[contains(@href, '/data/view/report/')]")
    for (an in a_nodes) {
      href <- xml2::xml_attr(an, "href")
      ltxt <- str_squish(xml2::xml_text(an))
      rid <- str_match(href, "/report/([0-9]+)")[, 2]
      yr_m <- str_extract(ltxt, "20[2-9][0-9]")
      if (!is.na(rid) && !is.na(yr_m)) {
        if (grepl("by County.*4[:.]3[:.]1", ltxt, ignore.case = TRUE)) series7_rpts[yr_m] <- rid
        else if (grepl("by County.*influenza", ltxt, ignore.case = TRUE)) flu_rpts[yr_m] <- rid
      }
    }
  }
}, error = function(e) NULL)

download_nm_pdf <- function(rid, prefix, yr) {
  dest <- sprintf("raw/nm_%s_%s_%s.pdf", prefix, yr, rid)
  if (!file.exists(dest) || file.info(dest)$size < 1000) {
    r <- tryCatch(httr::GET(sprintf("https://www.nmhealth.org/data/view/report/%s/", rid),
                            httr_cfg, httr::user_agent(ua_str),
                            httr::write_disk(dest, overwrite = TRUE), httr::timeout(45)),
                  error = function(e) NULL)
    if (is.null(r) || httr::status_code(r) != 200 || file.info(dest)$size < 1000) {
      if (file.exists(dest)) unlink(dest)
      return(NULL)
    }
  }
  dest
}

parse_nm_cov_pdf <- function(pdf_path) {
  txt <- paste(pdftools::pdf_text(pdf_path), collapse = "\n")
  lns <- str_squish(unlist(str_split(txt, "\n")))
  out <- list()
  for (ln in lns) {
    m <- str_match(ln, "^([A-Za-z .'\u00f1\u00d1*]+?)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9.]+)%?$")
    if (!is.na(m[1, 1])) {
      c_cl <- iconv(m[1, 2], to = "ASCII//TRANSLIT") %>%
        toupper() %>% str_remove("\\s+COUNTY$") %>% str_remove_all("[^A-Z0-9 ]") %>% str_squish()
      geo <- nm_fips$geography[match(c_cl, nm_fips$county_clean)]
      if (c_cl %in% c("NEW MEXICO", "STATE", "TOTAL", "STATEWIDE", "NM TOTAL")) geo <- "35"
      if (!is.na(geo)) {
        out[[length(out) + 1L]] <- tibble(
          geography = geo,
          pop = as.numeric(gsub(",", "", m[1, 3])),
          cnt = as.numeric(gsub(",", "", m[1, 4])),
          pct = as.numeric(m[1, 5])
        )
      }
    }
  }
  bind_rows(out)
}

# =============================================================================
# PART 1: NMSIIS 0-18 Years 4:3:1:3:3:1:4 Series Coverage (33 Counties + State)
# =============================================================================
cat("Downloading & parsing New Mexico NMSIIS 4:3:1:3:3:1:4 County PDFs (2015-present)...\n")
s7_list <- list()
for (yr in names(series7_rpts)) {
  pf <- download_nm_pdf(series7_rpts[[yr]], "7series", yr)
  if (!is.null(pf)) {
    df_p <- parse_nm_cov_pdf(pf)
    if (nrow(df_p) > 0) {
      if (!("35" %in% df_p$geography)) {
        st_r <- tibble(geography = "35", pop = sum(df_p$pop, na.rm = TRUE), cnt = sum(df_p$cnt, na.rm = TRUE)) %>%
          mutate(pct = round(cnt / pop * 100, 2))
        df_p <- bind_rows(df_p, st_r)
      }
      s7_list[[yr]] <- df_p %>%
        transmute(geography, time = sprintf("%s-01-01", yr), age = "0-18 Years",
                  iis_pop = pop, iis_7series_count = cnt, iis_7series_rate = pct)
    }
  }
}
data_routine <- bind_rows(s7_list) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# PART 2: NMSIIS 0-18 Years Influenza Coverage (33 Counties + State)
# =============================================================================
cat("Downloading & parsing New Mexico NMSIIS Influenza County PDFs (2015-present)...\n")
flu_list <- list()
for (yr in names(flu_rpts)) {
  pf <- download_nm_pdf(flu_rpts[[yr]], "flu", yr)
  if (!is.null(pf)) {
    df_p <- parse_nm_cov_pdf(pf)
    if (nrow(df_p) > 0) {
      if (!("35" %in% df_p$geography)) {
        st_r <- tibble(geography = "35", pop = sum(df_p$pop, na.rm = TRUE), cnt = sum(df_p$cnt, na.rm = TRUE)) %>%
          mutate(pct = round(cnt / pop * 100, 2))
        df_p <- bind_rows(df_p, st_r)
      }
      flu_list[[yr]] <- df_p %>%
        transmute(geography, time = sprintf("%s-01-01", yr), age = "0-18 Years",
                  iis_flu_pop = pop, iis_flu_count = cnt, iis_flu_rate = pct)
    }
  }
}
data_resp <- bind_rows(flu_list) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop") %>%
  arrange(geography, time)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

# =============================================================================
# PART 3: NMSIIS Measles (MMR) Coverage Rate Dashboard (33 Counties, by age)
#   https://www.nmhealth.org/about/phd/idb/imp/imdas/  (Power BI, public embed)
#   -> standard/data_mmr.csv.gz
# NMDOH publishes only the current snapshot, so each snapshot is kept in raw/
# under the dataset refresh date and the standard file is rebuilt from all of
# them. NMDOH: "Coverage rates are calculated using NMSIIS as the data source
# for both vaccination records and population denominators."
# =============================================================================
cat("Querying New Mexico NMSIIS Measles Coverage Rate dashboard (Power BI)...\n")
pbi_host <- "https://wabi-us-gov-iowa-api.analysis.usgovcloudapi.net"
pbi_rk <- "6d04485c-4bb4-4389-8f13-1e829be5d448"
pbi_headers <- httr::add_headers(
  "Accept" = "application/json", "Origin" = "https://app.powerbigov.us",
  "X-PowerBI-ResourceKey" = pbi_rk
)

# Minimal Power BI public "querydata" call returning the selected columns of
# one table as character (decodes the DSR row compression; see iis_nv).
query_pbi <- function(mid, entity_nm, cols) {
  sel <- lapply(cols, function(cc) list(
    Column = list(Expression = list(SourceRef = list(Source = "t")), Property = cc),
    Name = cc
  ))
  pl <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(SemanticQueryDataShapeCommand = list(
        Query = list(Version = 2L, From = list(list(Name = "t", Entity = entity_nm, Type = 0L)),
                     Select = sel),
        Binding = list(
          Primary = list(Groupings = list(list(Projections = I(0:(length(sel) - 1L))))),
          DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = 30000L))),
          Version = 1L
        ), ExecutionMetricsKind = 1L
      )))),
      QueryId = "", ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(), modelId = mid
  )
  rr <- httr::POST(paste0(pbi_host, "/public/reports/querydata?synchronous=true"),
                   body = jsonlite::toJSON(pl, auto_unbox = TRUE), encode = "raw",
                   httr_cfg, httr::user_agent(ua_str), pbi_headers,
                   httr::add_headers("Content-Type" = "application/json;charset=UTF-8"),
                   httr::timeout(60))
  httr::stop_for_status(rr)
  ds <- jsonlite::fromJSON(httr::content(rr, as = "text", encoding = "UTF-8"),
                           simplifyVector = FALSE)$results[[1]]$result$data$dsr$DS[[1]]
  vd <- ds$ValueDicts
  dm <- ds$PH[[1]]$DM0
  nc <- length(cols)
  if (is.null(dm) || length(dm) == 0) return(tibble())
  cd <- rep(NA_character_, nc)
  for (i in seq_along(dm[[1]]$S)) if (!is.null(dm[[1]]$S[[i]]$DN)) cd[i] <- dm[[1]]$S[[i]]$DN
  out <- lapply(seq_len(nc), function(j) rep(NA_character_, length(dm)))
  prv <- rep(NA_character_, nc)
  for (ri in seq_along(dm)) {
    it <- dm[[ri]]
    rm <- if (is.null(it$R)) 0L else as.integer(it$R)
    om <- if (is.null(it[["Ø"]])) 0L else as.integer(it[["Ø"]])
    ci <- 1L
    for (cj in seq_len(nc)) {
      bp <- cj - 1L
      if (bitwAnd(bitwShiftR(om, bp), 1L) == 1L) {
        v <- NA_character_
      } else if (bitwAnd(bitwShiftR(rm, bp), 1L) == 1L) {
        v <- prv[cj]
      } else {
        rv <- it$C[[ci]]; ci <- ci + 1L; dn <- cd[cj]
        v <- if (!is.na(dn) && !is.null(vd[[dn]]) && is.numeric(rv)) {
          as.character(vd[[dn]][[as.integer(rv) + 1L]])
        } else as.character(rv)
      }
      out[[cj]][ri] <- v
    }
    prv <- vapply(out, `[`, character(1), ri)
  }
  names(out) <- cols
  as_tibble(out)
}

mmr_snap <- tryCatch({
  me <- httr::GET(paste0(pbi_host, "/public/reports/", pbi_rk,
                         "/modelsAndExploration?preferReadOnlySession=true"),
                  httr_cfg, httr::user_agent(ua_str), pbi_headers, httr::timeout(45))
  httr::stop_for_status(me)
  mdl <- jsonlite::fromJSON(httr::content(me, as = "text", encoding = "UTF-8"),
                            simplifyVector = FALSE)$models[[1]]
  refresh_ms <- as.numeric(str_extract(mdl$lastRefreshTime, "[0-9]+"))
  snap_date <- as.Date(as.POSIXct(refresh_ms / 1000, origin = "1970-01-01", tz = "America/Denver"))
  cov <- query_pbi(mdl$id, "Coverage Rate", c("County", "Age Group", "Dose", "Coverage"))
  if (nrow(cov) == 0 || is.na(snap_date)) stop("empty Coverage Rate query")
  cov$snapshot_date <- format(snap_date, "%Y-%m-%d")
  cov
}, error = function(e) {
  warning("NM measles coverage dashboard query failed: ", conditionMessage(e))
  NULL
})
if (!is.null(mmr_snap)) {
  vroom::vroom_write(
    mmr_snap, sprintf("raw/nm_measles_coverage_%s.csv.gz", mmr_snap$snapshot_date[1]), delim = ","
  )
}

mmr_files <- sort(list.files("raw", "^nm_measles_coverage_.*\\.csv\\.gz$", full.names = TRUE))
mmr_raw_state <- list(hashes = unname(tools::md5sum(mmr_files)))
if (length(mmr_files) && !identical(process$mmr_raw_state, mmr_raw_state)) {
  mmr_raw <- bind_rows(lapply(mmr_files, function(f) {
    vroom::vroom(f, delim = ",", show_col_types = FALSE, col_types = vroom::cols(.default = "c"))
  }))
  data_mmr <- mmr_raw %>%
    mutate(
      county_clean = iconv(County, to = "ASCII//TRANSLIT") %>% toupper() %>%
        str_remove("\\s+COUNTY$") %>% str_remove_all("[^A-Z0-9 ]") %>% str_squish(),
      col = case_when(
        grepl("^At Least One Dose", Dose, ignore.case = TRUE) ~ "iis_mmr_rate",
        grepl("^Two Doses", Dose, ignore.case = TRUE) ~ "iis_mmr_2dose_rate",
        TRUE ~ NA_character_
      ),
      val = round(as.numeric(Coverage) * 100, 2),
      age = str_squish(`Age Group`)
    ) %>%
    left_join(nm_fips, by = "county_clean")
  bad <- unique(c(data_mmr$County[is.na(data_mmr$geography)], data_mmr$Dose[is.na(data_mmr$col)]))
  if (length(bad)) warning("NM measles coverage rows dropped (unmatched): ", paste(bad, collapse = ", "))
  data_mmr <- data_mmr %>%
    filter(!is.na(geography), !is.na(col)) %>%
    select(geography, time = snapshot_date, age, col, val) %>%
    distinct() %>%
    pivot_wider(names_from = col, values_from = val) %>%
    select(geography, time, age, any_of(c("iis_mmr_rate", "iis_mmr_2dose_rate"))) %>%
    arrange(time, geography, age)
  vroom::vroom_write(data_mmr, "standard/data_mmr.csv.gz", delim = ",")
  cat("  Saved standard/data_mmr.csv.gz:", nrow(data_mmr), "rows x", ncol(data_mmr), "cols\n")
  process$mmr_raw_state <- mmr_raw_state
  dcf::dcf_process_record(updated = process)
}

raw_state <- list(
  routine_rows = nrow(data_routine),
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(data_routine, data_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("New Mexico NMSIIS ingestion complete!\n")
