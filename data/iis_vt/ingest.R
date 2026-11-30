# =============================================================================
# Vermont Immunization Registry (VT IMR) Routine & Respiratory Data Ingestion
# Source 1: VT DOH Annual IMR HTML Reports (Routine Childhood Age 2 & Teen Age 15)
#   https://www.healthvermont.gov/sites/default/files/document/hsi-imr-annual-report-{2022..2024}.html
# Source 2: VT DOH Respiratory Virus Vaccination Power BI US Gov Dashboards
#   https://www.healthvermont.gov/stats/data-reporting-topic/respiratory-virus-vaccination-data
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(xml2)
library(jsonlite)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load Vermont FIPS lookup (State = "50", 14 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
vt_fips <- all_fips %>%
  filter(state == "VT", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

apim_base <- "https://wabi-us-gov-virginia-api.analysis.usgovcloudapi.net"
ua_str <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

query_pbi_table <- function(apim_url, resource_key, table_name, columns, top_n = 30000L) {
  me_resp <- httr::GET(
    paste0(apim_url, "/public/reports/", resource_key, "/modelsAndExploration?preferReadOnlySession=true"),
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(
      "Accept" = "application/json",
      "Origin" = "https://app.powerbigov.us",
      "Referer" = "https://app.powerbigov.us/",
      "X-PowerBI-ResourceKey" = resource_key
    ),
    httr::timeout(45)
  )
  httr::stop_for_status(me_resp)
  me_json <- jsonlite::fromJSON(httr::content(me_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  model_id <- me_json$models[[1]]$id

  select_items <- lapply(columns, function(col) {
    list(
      Column = list(Expression = list(SourceRef = list(Source = "t")), Property = col),
      Name = paste0(table_name, ".", col)
    )
  })

  payload <- list(
    version = "1.0.0",
    queries = list(list(
      Query = list(Commands = list(list(
        SemanticQueryDataShapeCommand = list(
          Query = list(
            Version = 2L,
            From = list(list(Name = "t", Entity = table_name, Type = 0L)),
            Select = select_items
          ),
          Binding = list(
            Primary = list(Groupings = list(list(Projections = I(0:(length(columns) - 1L))))),
            DataReduction = list(DataVolume = 4L, Primary = list(Window = list(Count = as.integer(top_n)))),
            Version = 1L
          ),
          ExecutionMetricsKind = 1L
        )
      ))),
      QueryId = "",
      ApplicationContext = list(DatasetId = "", Sources = list(list(ReportId = "")))
    )),
    cancelQueries = list(),
    modelId = model_id
  )

  q_resp <- httr::POST(
    paste0(apim_url, "/public/reports/querydata?synchronous=true"),
    body = jsonlite::toJSON(payload, auto_unbox = TRUE),
    encode = "raw",
    httr_cfg,
    httr::user_agent(ua_str),
    httr::add_headers(
      "Accept" = "application/json",
      "Content-Type" = "application/json;charset=UTF-8",
      "Origin" = "https://app.powerbigov.us",
      "Referer" = "https://app.powerbigov.us/",
      "X-PowerBI-ResourceKey" = resource_key
    ),
    httr::timeout(60)
  )
  httr::stop_for_status(q_resp)
  q_json <- jsonlite::fromJSON(httr::content(q_resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)

  ds <- q_json$results[[1]]$result$data$dsr$DS[[1]]
  vdicts <- ds$ValueDicts
  dm0 <- ds$PH[[1]]$DM0
  if (is.null(dm0) || length(dm0) == 0) return(tibble())

  n_cols <- length(columns)
  col_dicts <- rep(NA_character_, n_cols)
  if (!is.null(dm0[[1]]$S)) {
    for (idx_s in seq_along(dm0[[1]]$S)) {
      dn <- dm0[[1]]$S[[idx_s]]$DN
      if (!is.null(dn)) col_dicts[idx_s] <- dn
    }
  }

  n_rows <- length(dm0)
  mat <- vector("list", n_cols)
  for (j in seq_len(n_cols)) mat[[j]] <- rep(NA_character_, n_rows)
  prev <- rep(NA_character_, n_cols)

  for (r_i in seq_len(n_rows)) {
    item <- dm0[[r_i]]
    c_vals <- item$C
    r_mask <- if (is.null(item$R)) 0L else as.integer(item$R)
    o_mask <- if (is.null(item[["\u00d8"]])) 0L else as.integer(item[["\u00d8"]])
    cur <- rep(NA_character_, n_cols)
    c_idx <- 1L
    for (col_i in seq_len(n_cols)) {
      bit_pos <- col_i - 1L
      if (bitwAnd(bitwShiftR(o_mask, bit_pos), 1L) == 1L) {
        val <- NA_character_
      } else if (bitwAnd(bitwShiftR(r_mask, bit_pos), 1L) == 1L) {
        val <- prev[col_i]
      } else {
        raw_v <- c_vals[[c_idx]]
        c_idx <- c_idx + 1L
        dn <- col_dicts[col_i]
        if (!is.na(dn) && !is.null(vdicts[[dn]]) && is.numeric(raw_v)) {
          val <- as.character(vdicts[[dn]][[as.integer(raw_v) + 1L]])
        } else {
          val <- ifelse(is.null(raw_v), NA_character_, as.character(raw_v))
        }
      }
      cur[col_i] <- val
      mat[[col_i]][r_i] <- val
    }
    prev <- cur
  }
  names(mat) <- columns
  as_tibble(mat)
}

scale_pct <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  mx <- suppressWarnings(max(v, na.rm = TRUE))
  if (is.finite(mx) && mx <= 1.05) round(v * 100, 2) else round(v, 2)
}

# =============================================================================
# PART 1: Routine Childhood Age 2 & Teen Age 15 IMR HTML Reports (2021-present)
# =============================================================================
cat("Fetching Vermont IMR Annual HTML Reports (Age 2 & Age 15 county & state)...\n")
imr_rows <- list()
for (yr in 2022:as.integer(format(Sys.Date(), "%Y"))) {
  u_imr <- sprintf("https://www.healthvermont.gov/sites/default/files/document/hsi-imr-annual-report-%d.html", yr)
  resp <- tryCatch(
    httr::GET(u_imr, httr_cfg, httr::user_agent(ua_str), httr::timeout(45)),
    error = function(e) NULL
  )
  if (is.null(resp) || httr::status_code(resp) != 200) next
  html_txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  con <- gzfile(sprintf("raw/vt_imr_%d.html.gz", yr), "wt", encoding = "UTF-8")
  writeLines(html_txt, con)
  close(con)

  doc <- xml2::read_html(html_txt)
  scripts <- xml2::xml_find_all(doc, "//script[@type='application/json' and @data-for]")
  for (s in scripts) {
    w <- jsonlite::fromJSON(xml2::xml_text(s), simplifyVector = FALSE)
    x <- w$x
    if (is.null(x) || is.null(x$container) || is.null(x$data)) next
    hdrs <- xml2::read_html(x$container) %>% xml2::xml_find_all("//th") %>% xml2::xml_text() %>% str_squish()
    cols <- lapply(x$data, function(col) as.character(lapply(col, function(v) ifelse(is.null(v) || length(v) == 0, NA_character_, as.character(v[[1]])))))

    if (any(grepl("Coverage: Children Born", hdrs))) {
      vax_names <- cols[[1]]
      yr_hdrs <- hdrs[-1]
      for (j in seq_along(yr_hdrs)) {
        rep_yr <- suppressWarnings(as.integer(str_extract(yr_hdrs[j], "20[0-9]{2}")))
        if (is.na(rep_yr) || (j + 1L) > length(cols)) next
        imr_rows[[length(imr_rows) + 1L]] <- tibble(
          geography = "50",
          year = rep_yr,
          age = "Age 2",
          metric = vax_names,
          rate = scale_pct(cols[[j + 1L]]),
          count = NA_real_
        )
      }
    } else if (any(grepl("^Trend 20", hdrs)) && length(cols[[1]]) >= 14) {
      cnties <- toupper(str_squish(cols[[1]]))
      for (j in 2:(length(hdrs) - 1L)) {
        rep_yr <- suppressWarnings(as.integer(str_extract(hdrs[j], "20[0-9]{2}")))
        if (is.na(rep_yr) || j > length(cols)) next
        cell_str <- cols[[j]]
        rt <- suppressWarnings(as.numeric(str_extract(cell_str, "^[0-9.]+")))
        ct <- suppressWarnings(as.numeric(str_match(cell_str, "\\(([0-9,]+)\\)")[, 2]))
        imr_rows[[length(imr_rows) + 1L]] <- tibble(
          county_clean = cnties,
          year = rep_yr,
          age = "Age 2",
          metric = "All",
          rate = rt,
          count = ct
        ) %>%
          left_join(vt_fips, by = "county_clean") %>%
          filter(!is.na(geography)) %>%
          select(geography, year, age, metric, rate, count)
      }
    } else if (length(hdrs) >= 10 && hdrs[1] == "County" && any(hdrs == "Tdap") && length(cols) == 9) {
      cnties <- toupper(str_squish(cols[[1]]))
      teen_specs <- list(
        list(m = "Tdap",          ci = 2L, pi = 3L),
        list(m = "Meningococcal", ci = 4L, pi = 5L),
        list(m = "HPV 1+",        ci = 6L, pi = 7L),
        list(m = "HPV 2+",        ci = 8L, pi = 9L)
      )
      for (sp in teen_specs) {
        imr_rows[[length(imr_rows) + 1L]] <- tibble(
          county_clean = cnties,
          year = yr,
          age = "Age 15",
          metric = sp$m,
          rate = suppressWarnings(as.numeric(cols[[sp$pi]])),
          count = suppressWarnings(as.numeric(gsub(",", "", cols[[sp$ci]])))
        ) %>%
          left_join(vt_fips, by = "county_clean") %>%
          filter(!is.na(geography)) %>%
          select(geography, year, age, metric, rate, count)
      }
    }
  }
}

imr_vax_map <- c(
  "All"           = "7series",
  "DTaP"          = "dtap",
  "Polio"         = "polio",
  "MMR"           = "mmr",
  "Hib"           = "hib",
  "HepB"          = "hepb",
  "Varicella"     = "varicella",
  "PCV"           = "pcv",
  "Tdap"          = "tdap",
  "Meningococcal" = "meningococcal",
  "HPV 1+"        = "hpv_1dose",
  "HPV 2+"        = "hpv"
)

imr_df <- bind_rows(imr_rows) %>%
  mutate(
    slug = imr_vax_map[str_squish(metric)],
    time = sprintf("%04d-12-31", year)
  ) %>%
  filter(!is.na(geography), !is.na(slug), !is.na(year))

imr_rates <- imr_df %>%
  filter(!is.na(rate)) %>%
  transmute(geography, time, age, col = paste0("iis_", slug, "_rate"), val = round(rate, 2))
imr_counts <- imr_df %>%
  filter(!is.na(count)) %>%
  transmute(geography, time, age, col = paste0("iis_", slug, "_count"), val = count)

data_imr <- bind_rows(imr_rates, imr_counts) %>%
  group_by(geography, time, age, col) %>%
  summarise(val = tail(na.omit(val), 1), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_imr, "standard/data_routine.csv.gz", delim = ",")
cat("  Saved standard/data_routine.csv.gz:", nrow(data_imr), "rows x", ncol(data_imr), "cols\n")

# =============================================================================
# PART 2: Respiratory Virus Vaccination (COVID-19, Flu, Infant & Adult RSV)
# =============================================================================
cat("Fetching Vermont Respiratory Virus Vaccination Power BI tables...\n")
resp_rks <- c("329655ad-3274-4cb2-aac5-9a7c00b40383", "2c21dff1-8e78-4087-b4e3-3f3e3ea137bc")
resp_dfs <- list()
for (rk in resp_rks) {
  df_r <- tryCatch(
    query_pbi_table(
      apim_base, rk, "VaccinationData",
      c("Geography", "Vaccine", "Year", "YearDisplay", "Category1", "Subcategory1",
        "Category2", "Subcategory2", "Numerator", "Denominator", "Percent")
    ),
    error = function(e) NULL
  )
  if (!is.null(df_r) && nrow(df_r) > 0) resp_dfs[[length(resp_dfs) + 1L]] <- df_r
}

raw_resp <- bind_rows(resp_dfs) %>% distinct()
vroom::vroom_write(raw_resp, "raw/vt_respiratory.csv.gz", delim = ",")

resp_vax_slug <- c(
  "COVID"             = "covid",
  "Flu"               = "flu",
  "COVIDFlu"          = "covid_flu",
  "RSV infants"       = "rsv_infant",
  "RSV vaccine (75+)" = "rsv"
)

resp_cleaned <- raw_resp %>%
  filter(
    is.na(Category2) | Category2 %in% c("", "None", "Overall", "All"),
    is.na(Category1) | Category1 %in% c("", "None", "Overall", "All", "Age", "Age Group", "County", "Geography", "Statewide")
  ) %>%
  mutate(
    geo_up = toupper(str_squish(str_remove(Geography, "\\s+COUNTY$"))),
    season = str_squish(coalesce(YearDisplay, Year)),
    end_yr_2 = suppressWarnings(as.integer(str_match(season, "-([0-9]{2,4})$")[, 2])),
    end_yr = case_when(
      !is.na(end_yr_2) & end_yr_2 < 100 ~ 2000L + end_yr_2,
      !is.na(end_yr_2) ~ end_yr_2,
      TRUE ~ suppressWarnings(as.integer(str_extract(season, "20[0-9]{2}")))
    ),
    time = ifelse(!is.na(end_yr), sprintf("%04d-05-31", end_yr), NA_character_),
    age = ifelse(is.na(Subcategory1) | Subcategory1 %in% c("", "None", "Overall", "All", "Vermont") | Subcategory1 == Geography,
                 "All", str_squish(Subcategory1)),
    slug = resp_vax_slug[str_squish(Vaccine)],
    rate = scale_pct(Percent),
    num  = suppressWarnings(as.numeric(Numerator)),
    den  = suppressWarnings(as.numeric(Denominator))
  ) %>%
  left_join(vt_fips, by = c("geo_up" = "county_clean")) %>%
  mutate(
    geography = ifelse(geo_up %in% c("VERMONT", "VT", "STATEWIDE", "STATE", "ALL"), "50", geography)
  ) %>%
  filter(!is.na(geography), !is.na(time), !is.na(slug))

resp_long <- bind_rows(
  resp_cleaned %>% filter(!is.na(rate)) %>% transmute(geography, time, season, age, col = paste0("iis_", slug, "_rate"), val = rate),
  resp_cleaned %>% filter(!is.na(num))  %>% transmute(geography, time, season, age, col = paste0("iis_", slug, "_count"), val = num),
  resp_cleaned %>% filter(!is.na(den))  %>% transmute(geography, time, season, age, col = paste0("iis_", slug, "_pop"), val = den)
)

data_resp <- resp_long %>%
  group_by(geography, time, season, age, col) %>%
  summarise(val = first(na.omit(val)), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = val) %>%
  arrange(geography, time, season, age)

vroom::vroom_write(data_resp, "standard/data_respiratory.csv.gz", delim = ",")
cat("  Saved standard/data_respiratory.csv.gz:", nrow(data_resp), "rows x", ncol(data_resp), "cols\n")

raw_state <- list(
  routine_rows = nrow(data_imr),
  resp_rows = nrow(data_resp),
  hash = digest::digest(list(data_imr, raw_resp))
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Vermont VT IMR ingestion complete!\n")
