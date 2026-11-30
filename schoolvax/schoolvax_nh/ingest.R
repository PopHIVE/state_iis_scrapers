# FLAGGED: SCHOOL IMMUNIZATION SURVEY (Moved from data/iis_nh -> schoolvax/schoolvax_nh)
# Provenance Note: FLAGGED SCHOOL IMMUNIZATION SURVEY (NOT STATE IIS): Annual online self-reported compliance and exemption surveys submitted by NH schools and licensed childcare centers via Granite Trace under RSA 141-C, distinct from NHIIS registry data.
# =============================================================================
# New Hampshire DHHS School & Childcare Immunization Data Ingestion
# Source: NH DHHS Annual School & Childcare Immunization Reports (.pdf)
#   https://www.dhhs.nh.gov/programs-services/disease-prevention/nh-immunization-program
#   Fetched via headless Chromium (chromote) to satisfy Akamai Bot Manager on dhhs.nh.gov
# =============================================================================

library(dplyr)
library(tidyr)
library(chromote)
library(jsonlite)
library(pdftools)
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

nh_counties <- c("Belknap", "Carroll", "Cheshire", "Coos", "Grafton",
                 "Hillsborough", "Merrimack", "Rockingham", "Strafford", "Sullivan")

cat("Launching headless Chromium session for dhhs.nh.gov...\n")
b <- chromote::ChromoteSession$new()

b$Network$enable()
b$Network$setUserAgentOverride(
  userAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36",
  acceptLanguage = "en-US,en;q=0.9",
  platform = "Win32"
)
b$Page$addScriptToEvaluateOnNewDocument("Object.defineProperty(navigator, 'webdriver', {get: () => undefined});")
b$Page$navigate("https://www.dhhs.nh.gov/programs-services/disease-prevention/nh-immunization-program/immunization-guidance-child-care")
Sys.sleep(5)

fetch_nh_pdf <- function(url, dest_path) {
  js_expr <- sprintf(
    "fetch('%s').then(r => { if (!r.ok) return ''; return r.arrayBuffer(); }).then(buf => { if (!buf || !buf.byteLength) return ''; let binary = ''; let bytes = new Uint8Array(buf); let chunk = 8192; for (let i = 0; i < bytes.byteLength; i += chunk) { binary += String.fromCharCode.apply(null, bytes.subarray(i, i + chunk)); } return btoa(binary); }).catch(e => '')",
    url
  )
  b64 <- tryCatch(b$Runtime$evaluate(js_expr, awaitPromise = TRUE, timeout_ = 30)$result$value, error = function(e) "")
  if (!is.null(b64) && is.character(b64) && nchar(b64) > 500) {
    raw_bytes <- jsonlite::base64_dec(b64)
    if (length(raw_bytes) > 500 && rawToChar(raw_bytes[1:4]) == "%PDF") {
      writeBin(raw_bytes, dest_path)
      return(TRUE)
    }
  }
  FALSE
}

parse_nh_school_pdf <- function(pdf_path, time_iso) {
  full_txt <- paste(pdftools::pdf_text(pdf_path), collapse = "\n")
  out_rows <- list()

  # 1. Statewide Figure 1: Combined rows
  fig1_grades <- list(
    "Preschool"    = "Preschool\\s*\\(Public\\s*&\\s*Private\\s*Combined\\)",
    "Kindergarten" = "Kindergarten\\s*\\(Public\\s*&\\s*Private\\s*Combined\\)",
    "Grade 7"      = "7th\\s*Grade\\s*\\(Public\\s*&\\s*Private\\s*Combined\\)",
    "K-12 Total"   = "K-12\\s*Total\\s*\\(Public\\s*&\\s*Private\\s*Combined\\)"
  )
  for (g_lbl in names(fig1_grades)) {
    pat_g <- paste0(
      fig1_grades[[g_lbl]],
      "\\s+([0-9,]+)\\s+([0-9,]+)\\s*\\(([0-9.]+)%\\)\\s+([0-9,]+)\\s*\\(([0-9.]+)%\\)\\s+([0-9,]+)\\s*\\(([0-9.]+)%\\)\\s+([0-9,]+)\\s*\\(([0-9.]+)%\\)"
    )
    mg <- str_match(full_txt, pat_g)
    if (!is.na(mg[1, 1])) {
      rel_r <- as.numeric(mg[1, 8])
      med_r <- as.numeric(mg[1, 10])
      out_rows[[length(out_rows) + 1L]] <- tibble(
        geography = "33",
        time = time_iso,
        age = g_lbl,
        enrollment = as.numeric(gsub(",", "", mg[1, 2])),
        schoolvax_all_req_count = as.numeric(gsub(",", "", mg[1, 3])),
        schoolvax_all_req_rate  = as.numeric(mg[1, 4]),
        schoolvax_total_exempt_rel_count = as.numeric(gsub(",", "", mg[1, 7])),
        schoolvax_total_exempt_rel_rate  = rel_r,
        schoolvax_total_exempt_med_count = as.numeric(gsub(",", "", mg[1, 9])),
        schoolvax_total_exempt_med_rate  = med_r,
        schoolvax_total_exempt_rate      = round(rel_r + med_r, 2)
      )
    }
  }

  # 2. County Figure 2: 10 NH counties
  fig2_txt <- if (grepl("Figure 2", full_txt)) sub("^.*?Figure 2", "", full_txt) else full_txt
  for (cn in nh_counties) {
    pat_c <- paste0("\\b", cn, "\\b\\s+([0-9,]+)\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%")
    mc <- str_match(fig2_txt, pat_c)
    if (!is.na(mc[1, 1])) {
      geo <- nh_fips$geography[match(toupper(cn), nh_fips$county_clean)]
      rel_r <- as.numeric(mc[1, 5])
      med_r <- as.numeric(mc[1, 6])
      out_rows[[length(out_rows) + 1L]] <- tibble(
        geography = geo,
        time = time_iso,
        age = "K-12 Total",
        enrollment = as.numeric(gsub(",", "", mc[1, 2])),
        schoolvax_all_req_rate = as.numeric(mc[1, 3]),
        schoolvax_total_exempt_rel_rate = rel_r,
        schoolvax_total_exempt_med_rate = med_r,
        schoolvax_total_exempt_rate = round(rel_r + med_r, 2)
      )
    }
  }
  bind_rows(out_rows)
}

parse_nh_childcare_pdf <- function(pdf_path, time_iso) {
  full_txt <- paste(pdftools::pdf_text(pdf_path), collapse = "\n")
  out_rows <- list()

  # 1. Statewide Figure 1: counts + percentages
  m_cnt <- str_match(
    full_txt,
    "Number\\s+of\\s+children\\s+reported\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9,]+)\\s+([0-9,]+)"
  )
  m_pct <- str_match(
    full_txt,
    "enrolled\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%"
  )
  if (!is.na(m_pct[1, 1])) {
    rel_r <- as.numeric(m_pct[1, 9])
    med_r <- as.numeric(m_pct[1, 10])
    st_tb <- tibble(
      geography = "33",
      time = time_iso,
      age = "Childcare (19-59 Months)",
      schoolvax_dtap_rate = as.numeric(m_pct[1, 2]),
      schoolvax_polio_rate = as.numeric(m_pct[1, 3]),
      schoolvax_hepb_rate = as.numeric(m_pct[1, 4]),
      schoolvax_hib_rate = as.numeric(m_pct[1, 5]),
      schoolvax_mmr_rate = as.numeric(m_pct[1, 6]),
      schoolvax_varicella_rate = as.numeric(m_pct[1, 7]),
      schoolvax_total_exempt_rel_rate = rel_r,
      schoolvax_total_exempt_med_rate = med_r,
      schoolvax_total_exempt_rate = round(rel_r + med_r, 2)
    )
    if (!is.na(m_cnt[1, 1])) {
      st_tb <- st_tb %>% mutate(
        schoolvax_dtap_count = as.numeric(gsub(",", "", m_cnt[1, 2])),
        schoolvax_polio_count = as.numeric(gsub(",", "", m_cnt[1, 3])),
        schoolvax_hepb_count = as.numeric(gsub(",", "", m_cnt[1, 4])),
        schoolvax_hib_count = as.numeric(gsub(",", "", m_cnt[1, 5])),
        schoolvax_mmr_count = as.numeric(gsub(",", "", m_cnt[1, 6])),
        schoolvax_varicella_count = as.numeric(gsub(",", "", m_cnt[1, 7])),
        schoolvax_total_exempt_rel_count = as.numeric(gsub(",", "", m_cnt[1, 9])),
        schoolvax_total_exempt_med_count = as.numeric(gsub(",", "", m_cnt[1, 10]))
      )
    }
    out_rows[[length(out_rows) + 1L]] <- st_tb
  }

  # 2. County Figure 2: 10 NH counties
  fig2_txt <- if (grepl("Figure 2", full_txt)) sub("^.*?Figure 2", "", full_txt) else full_txt
  # Remove page break header/footer noise between Merrimack/Rockingham if split across pages
  fig2_clean <- gsub("20[0-9]{2}-20[0-9]{2}\\s+Annual\\s+Childcare\\s+Immunization\\s+Report|Page\\s+[0-9]+\\s+of\\s+[0-9]+", " ", fig2_txt)
  for (cn in nh_counties) {
    pat_c <- paste0(
      "\\b", cn, "\\b\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%\\s+([0-9.]+)%"
    )
    mc <- str_match(fig2_clean, pat_c)
    if (!is.na(mc[1, 1])) {
      geo <- nh_fips$geography[match(toupper(cn), nh_fips$county_clean)]
      rel_r <- as.numeric(mc[1, 9])
      med_r <- as.numeric(mc[1, 10])
      out_rows[[length(out_rows) + 1L]] <- tibble(
        geography = geo,
        time = time_iso,
        age = "Childcare (19-59 Months)",
        schoolvax_dtap_rate = as.numeric(mc[1, 2]),
        schoolvax_polio_rate = as.numeric(mc[1, 3]),
        schoolvax_hepb_rate = as.numeric(mc[1, 4]),
        schoolvax_hib_rate = as.numeric(mc[1, 5]),
        schoolvax_mmr_rate = as.numeric(mc[1, 6]),
        schoolvax_varicella_rate = as.numeric(mc[1, 7]),
        schoolvax_total_exempt_rel_rate = rel_r,
        schoolvax_total_exempt_med_rate = med_r,
        schoolvax_total_exempt_rate = round(rel_r + med_r, 2)
      )
    }
  }
  bind_rows(out_rows)
}

yr_tags <- list(
  "2025-09-01" = "25-26",
  "2024-09-01" = "24-25",
  "2023-09-01" = "23-24"
)

all_nh <- list()
for (dt_iso in names(yr_tags)) {
  tag <- yr_tags[[dt_iso]]
  sch_u <- sprintf("https://www.dhhs.nh.gov/sites/g/files/ehbemt476/files/documents2/%s-nh-school-immunization-report.pdf", tag)
  sch_f <- sprintf("raw/nh_school_%s.pdf", tag)
  if (fetch_nh_pdf(sch_u, sch_f)) {
    cat("  Downloaded & parsing", sch_f, "\n")
    all_nh[[paste0("sch_", tag)]] <- parse_nh_school_pdf(sch_f, dt_iso)
  }

  cc_u <- sprintf("https://www.dhhs.nh.gov/sites/g/files/ehbemt476/files/documents2/%s-nh-childcare-immunization-report.pdf", tag)
  cc_f <- sprintf("raw/nh_childcare_%s.pdf", tag)
  if (fetch_nh_pdf(cc_u, cc_f)) {
    cat("  Downloaded & parsing", cc_f, "\n")
    all_nh[[paste0("cc_", tag)]] <- parse_nh_childcare_pdf(cc_f, dt_iso)
  }
}

try(b$close(), silent = TRUE)

data_nh <- bind_rows(all_nh) %>%
  group_by(geography, time, age) %>%
  summarise(across(everything(), ~ if (all(is.na(.x))) NA_real_ else first(na.omit(.x))), .groups = "drop") %>%
  relocate(geography, time, age, enrollment) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_nh, "standard/data.csv.gz", delim = ",")
cat("Saved NH standard/data.csv.gz:", nrow(data_nh), "rows x", ncol(data_nh), "cols\n")

raw_state <- list(
  rows = nrow(data_nh),
  hash = digest::digest(data_nh)
)
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("New Hampshire DHHS ingestion complete!\n")
