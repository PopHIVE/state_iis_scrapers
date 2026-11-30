# =============================================================================
# West Virginia Statewide Immunization Information System (WVSIIS) Ingestion
# Source: WV DHHR / OEPS Vaccination Coverage Dashboard (Tableau Server)
#   https://tableau.dhhr.wv.gov/views/WVVaccinationCoverageDashboard_17648800697450/VaccinationCoverageDashboard
# =============================================================================

library(dplyr)
library(tidyr)
library(httr)
library(readr)
library(vroom)
library(stringr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Load West Virginia FIPS lookup (State = "54", 55 counties)
all_fips <- vroom::vroom("../../resources/all_fips.csv.gz", show_col_types = FALSE)
wv_fips <- all_fips %>%
  filter(state == "WV", nchar(geography) == 5) %>%
  mutate(
    county_clean = geography_name %>%
      toupper() %>%
      str_remove("\\s+COUNTY$") %>%
      str_squish()
  ) %>%
  select(geography, county_clean)

wv_base <- "https://tableau.dhhr.wv.gov"
wv_wb   <- "WVVaccinationCoverageDashboard_17648800697450"
wv_view <- "VaccinationCoverageDashboard"
wv_vloc <- paste0(wv_base, "/views/", wv_wb, "/", wv_view, "?:embed=y&:showVizHome=no&:redirect=auth")
ua_str  <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
httr_cfg <- httr::config(ssl_verifypeer = FALSE)

cat("Initializing WVSIIS Tableau session on tableau.dhhr.wv.gov...\n")
h <- httr::handle(wv_base)
httr::GET(wv_vloc, handle = h, httr_cfg, httr::user_agent(ua_str), httr::timeout(30))
httr::POST(
  paste0(wv_base, "/vizql/w/", wv_wb, "/v/", wv_view, "/startSession/viewing?:embed=y&:showVizHome=no&:redirect=auth"),
  body = "",
  encode = "raw",
  handle = h,
  httr_cfg,
  httr::user_agent(ua_str),
  httr::add_headers(
    "Accept" = "application/json",
    "Content-Type" = "application/x-www-form-urlencoded",
    "Tableau-Viz-Location" = wv_vloc
  ),
  httr::timeout(30)
)

vax_map <- c(
  "DTaP/Tdap/Td"  = "dtap_tdap",
  "MMR"           = "mmr",
  "Polio"         = "polio",
  "HepB"          = "hepb",
  "HepA"          = "hepa",
  "Varicella"     = "varicella",
  "HPV"           = "hpv",
  "Meningococcal" = "meningococcal",
  "Hib"           = "hib",
  "Rotavirus"     = "rotavirus",
  "Influenza"     = "flu",
  "RSV"           = "rsv"
)

years <- 2020:as.integer(format(Sys.Date(), "%Y"))
raw_rows <- list()

cat("Downloading WVSIIS county client & dose counts across", length(vax_map), "vaccines x", length(years), "years...\n")
for (vf in names(vax_map)) {
  v_slug <- vax_map[[vf]]
  for (yr in years) {
    resp <- tryCatch(
      httr::GET(
        paste0(wv_base, "/views/", wv_wb, "/", wv_view, ".csv"),
        query = list(
          "Special Note (group)" = "",
          "Age (group)"          = "",
          "Vaccine Family"       = vf,
          "yr:Vacc_Date:ok"      = as.character(yr)
        ),
        handle = h,
        httr_cfg,
        httr::user_agent(ua_str),
        httr::add_headers("Referer" = wv_vloc),
        httr::timeout(30)
      ),
      error = function(e) NULL
    )
    if (is.null(resp) || httr::status_code(resp) != 200) next
    txt <- httr::content(resp, as = "text", encoding = "UTF-8")
    if (nchar(str_trim(txt)) < 20 || !grepl("County", txt)) next
    df_chunk <- suppressMessages(readr::read_csv(I(txt), col_types = readr::cols(.default = "c"), show_col_types = FALSE))
    if (nrow(df_chunk) == 0) next
    df_chunk$vaccine_family <- vf
    df_chunk$vax_slug <- v_slug
    df_chunk$year <- yr
    raw_rows[[length(raw_rows) + 1L]] <- df_chunk
  }
}

raw_wv <- bind_rows(raw_rows)
if (nrow(raw_wv) == 0) stop("No data returned from WVSIIS Tableau CSV endpoint.")
vroom::vroom_write(raw_wv, "raw/wv_wvsiis_county.csv.gz", delim = ",")
cat("  Raw WVSIIS rows:", nrow(raw_wv), "\n")

county_parsed <- raw_wv %>%
  mutate(
    county_clean = toupper(str_squish(str_remove(County, "\\s+COUNTY$"))),
    clients = suppressWarnings(as.numeric(gsub(",", "", `Total Clients`))),
    doses   = suppressWarnings(as.numeric(gsub(",", "", `Vax Total`))),
    time    = sprintf("%04d-12-31", year)
  ) %>%
  left_join(wv_fips, by = "county_clean") %>%
  filter(!is.na(geography), !is.na(time))

# Compute statewide ("54") rollup across all 55 WV counties
state_parsed <- county_parsed %>%
  group_by(time, vax_slug) %>%
  summarise(
    clients = sum(clients, na.rm = TRUE),
    doses   = sum(doses, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(geography = "54")

combined_long <- bind_rows(
  county_parsed %>% select(geography, time, vax_slug, clients, doses),
  state_parsed
) %>%
  pivot_longer(cols = c(clients, doses), names_to = "stat_type", values_to = "val") %>%
  mutate(
    col_name = ifelse(
      stat_type == "clients",
      paste0("iis_", vax_slug, "_count"),
      paste0("iis_", vax_slug, "_doses_count")
    )
  ) %>%
  group_by(geography, time, col_name) %>%
  summarise(val = first(na.omit(val)), .groups = "drop")

data_wv <- combined_long %>%
  pivot_wider(names_from = col_name, values_from = val) %>%
  arrange(geography, time)

vroom::vroom_write(data_wv, "standard/data.csv.gz", delim = ",")
cat("Saved WV standard/data.csv.gz:", nrow(data_wv), "rows x", ncol(data_wv), "cols\n")

raw_state <- list(
  raw_rows = nrow(raw_wv),
  hash = digest::digest(raw_wv)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("West Virginia WVSIIS ingestion complete!\n")
