# =============================================================================
# Utah Statewide Immunization Information System (USIIS) Ingestion
# Source: Utah Department of Health and Human Services (Utah DHHS)
#   Dashboard: https://avrpublic.dhhs.utah.gov/imms_dashboard/
# Provenance Rule:
#   Strictly extracts USIIS registry DataTables ONLY (`usiischildhoodtable`,
#   `USIISTeenHPVTable`, `USIISTeenOtherTable`, `USIISTeenMeningTable`,
#   `AdultTable`, `usiischildflutable`, `usiisadultflutable`).
#   CDC NIS, BRFSS survey estimates, and school survey tables (`schoolvax/schoolvax_ut`)
#   are strictly excluded.
# Geography Rule:
#   Raw files retain all 13 Utah LHDs + State of Utah; standardized outputs map
#   Statewide ("49") and Utah's 7 single-county LHDs (49011, 49035, 49037,
#   49043, 49045, 49049, 49051) to exact FIPS codes.
# =============================================================================

library(dplyr)
library(tidyr)
library(chromote)
library(jsonlite)
library(vroom)
library(stringr)
library(purrr)

dir.create("raw", showWarnings = FALSE, recursive = TRUE)
dir.create("standard", showWarnings = FALSE, recursive = TRUE)

process <- dcf::dcf_process_record()

# Strict FIPS mapping: State of Utah ("49") + 7 single-county LHDs (1-to-1 county FIPS)
map_ut_fips <- function(lhd_label) {
  s <- toupper(str_squish(as.character(lhd_label)))
  case_when(
    s %in% c("STATE OF UTAH", "UTAH STATEWIDE") ~ "49",
    grepl("^DAVIS\\b", s)                       ~ "49011",
    grepl("^SALT LAKE\\b", s)                   ~ "49035",
    grepl("^SAN JUAN\\b", s)                    ~ "49037",
    grepl("^SUMMIT\\b", s)                      ~ "49043",
    grepl("^TOOELE\\b", s)                      ~ "49045",
    grepl("^UTAH\\s+COUNTY\\b", s)              ~ "49049",
    s == "UTAH"                                 ~ "49049",
    grepl("^WASATCH\\b", s)                     ~ "49051",
    TRUE                                        ~ NA_character_
  )
}

extract_ut_usiis <- function() {
  cat("Launching headless Chrome to extract USIIS tables from avrpublic.dhhs.utah.gov/imms_dashboard/...\n")
  b <- ChromoteSession$new()
  on.exit(try(b$close(), silent = TRUE), add = TRUE)

  b$Page$navigate("https://avrpublic.dhhs.utah.gov/imms_dashboard/")
  Sys.sleep(9)

  # Unhide ONLY the 7 USIIS DT outputs and force full-table length (500 rows) via preXhr.dt
  b$Runtime$evaluate('
    window._dt_xhr = {};
    jQuery(document).on("preXhr.dt", function(e, settings, data) {
      data.length = 500;
    });
    jQuery(document).on("xhr.dt", function(e, settings, json) {
      var id = jQuery(settings.nTable).closest(".datatables").attr("id") || settings.sTableId;
      window._dt_xhr[id] = json;
    });
    var usiis_tabs = [
      "Early childhood immunizations",
      "Teen immunizations",
      "Adult Immunizations",
      "Influenza Immunizations"
    ];
    document.querySelectorAll(".tab-pane").forEach(function(el) {
      var dv = el.getAttribute("data-value");
      if (usiis_tabs.indexOf(dv) >= 0 || el.id === "shiny-tab-Dashboard") {
        el.classList.add("active", "in", "show");
        el.style.display = "block";
      }
    });
    var usiis_ids = [
      "usiischildhoodtable",
      "USIISTeenHPVTable",
      "USIISTeenOtherTable",
      "USIISTeenMeningTable",
      "AdultTable",
      "usiischildflutable",
      "usiisadultflutable"
    ];
    for (var id of usiis_ids) {
      Shiny.setInputValue(".clientdata_output_" + id + "_hidden", false, {priority: "event"});
    }
    jQuery(window).trigger("resize");
  ')
  Sys.sleep(6)

  # Iterate all USIIS dropdown combinations inside Chrome (zero NIS/BRFSS/School queries)
  cat("Iterating USIIS Early Childhood, Teen, Adult, and Influenza cohorts across LHDs...\n")
  js_extract_all <- '
    (async function() {
      function sleep(ms) { return new Promise(function(r) { setTimeout(r, ms); }); }
      function getOpts(selId) {
        var el = document.getElementById(selId);
        if (el && el.selectize) {
          return Object.values(el.selectize.options).map(function(o) { return o.value; });
        }
        return [];
      }
      async function setSelectAndWait(selId, val, waitIds) {
        var el = document.getElementById(selId);
        var cur = el && el.selectize ? el.selectize.getValue() : jQuery("#" + selId).val();
        if (cur !== val) {
          for (var wid of waitIds) { window._dt_xhr[wid] = null; }
          if (el && el.selectize) {
            el.selectize.setValue(val);
          } else {
            Shiny.setInputValue(selId, val);
          }
          for (var i = 0; i < 60; i++) {
            await sleep(150);
            var ready = waitIds.every(function(wid) { return window._dt_xhr[wid] !== null && window._dt_xhr[wid] !== undefined; });
            if (ready) break;
          }
        } else {
          for (var i = 0; i < 40; i++) {
            var ready0 = waitIds.every(function(wid) { return window._dt_xhr[wid] !== null && window._dt_xhr[wid] !== undefined; });
            if (ready0) break;
            await sleep(150);
          }
        }
      }

      var result = {
        childhood: [],
        teen_hpv: [],
        teen_other: [],
        teen_mening: [],
        adult: [],
        flu_child: [],
        flu_adult: []
      };

      // 1. Early Childhood USIIS: LHD x agelhd
      var childLhds = getOpts("LHD");
      var childAges = getOpts("agelhd");
      for (var lhd of childLhds) {
        await setSelectAndWait("LHD", lhd, ["usiischildhoodtable"]);
        for (var ag of childAges) {
          await setSelectAndWait("agelhd", ag, ["usiischildhoodtable"]);
          var cj = window._dt_xhr["usiischildhoodtable"];
          if (cj && cj.data) {
            result.childhood.push({ selected_lhd: lhd, selected_age: ag, rows: cj.data });
          }
        }
      }

      // 2. Teen USIIS: USIISTeenLHD -> USIISTeenHPVTable, USIISTeenOtherTable, USIISTeenMeningTable
      var teenLhds = getOpts("USIISTeenLHD");
      for (var tlhd of teenLhds) {
        await setSelectAndWait("USIISTeenLHD", tlhd, ["USIISTeenHPVTable", "USIISTeenOtherTable", "USIISTeenMeningTable"]);
        if (window._dt_xhr["USIISTeenHPVTable"] && window._dt_xhr["USIISTeenHPVTable"].data) {
          result.teen_hpv.push({ selected_lhd: tlhd, rows: window._dt_xhr["USIISTeenHPVTable"].data });
        }
        if (window._dt_xhr["USIISTeenOtherTable"] && window._dt_xhr["USIISTeenOtherTable"].data) {
          result.teen_other.push({ selected_lhd: tlhd, rows: window._dt_xhr["USIISTeenOtherTable"].data });
        }
        if (window._dt_xhr["USIISTeenMeningTable"] && window._dt_xhr["USIISTeenMeningTable"].data) {
          result.teen_mening.push({ selected_lhd: tlhd, rows: window._dt_xhr["USIISTeenMeningTable"].data });
        }
      }

      // 3. Adult USIIS: Immunization -> AdultTable (contains all 13 LHDs + State of Utah per draw)
      var adultImms = getOpts("Immunization");
      for (var imm of adultImms) {
        await setSelectAndWait("Immunization", imm, ["AdultTable"]);
        if (window._dt_xhr["AdultTable"] && window._dt_xhr["AdultTable"].data) {
          result.adult.push({ immunization: imm, rows: window._dt_xhr["AdultTable"].data });
        }
      }

      // 4. Influenza USIIS: fluLHD -> usiischildflutable & usiisadultflutable
      var fluLhds = getOpts("fluLHD");
      for (var flhd of fluLhds) {
        await setSelectAndWait("fluLHD", flhd, ["usiischildflutable", "usiisadultflutable"]);
        if (window._dt_xhr["usiischildflutable"] && window._dt_xhr["usiischildflutable"].data) {
          result.flu_child.push({ selected_lhd: flhd, rows: window._dt_xhr["usiischildflutable"].data });
        }
        if (window._dt_xhr["usiisadultflutable"] && window._dt_xhr["usiisadultflutable"].data) {
          result.flu_adult.push({ selected_lhd: flhd, rows: window._dt_xhr["usiisadultflutable"].data });
        }
      }

      return JSON.stringify(result);
    })()
  '

  raw_json_res <- b$Runtime$evaluate(js_extract_all, awaitPromise = TRUE, timeout_ = 240)
  jsonlite::fromJSON(raw_json_res$result$value, simplifyVector = FALSE)
}

payload <- extract_ut_usiis()

# Parse 1: Early Childhood USIIS (`usiischildhoodtable`: Age | Report year | LHD | Dose | Coverage % | Tooltip)
df_child_raw <- map_dfr(payload$childhood, function(item) {
  map_dfr(item$rows, function(r) {
    tibble(
      source_table = "usiischildhoodtable",
      selected_lhd = as.character(item$selected_lhd),
      lhd_cell     = as.character(r[[3]]),
      age_raw      = as.character(r[[1]]),
      year         = suppressWarnings(as.integer(r[[2]])),
      vaccine_dose = as.character(r[[4]]),
      numerator    = NA_real_,
      denominator  = NA_real_,
      percent      = suppressWarnings(as.numeric(gsub("[%,]", "", as.character(r[[5]]))))
    )
  })
}) %>% distinct()

# Parse 2: Teen USIIS (`USIISTeenHPVTable`, `USIISTeenOtherTable`, `USIISTeenMeningTable`)
# Note: In USIISTeenOtherTable, Utah DHHS swapped Numerator/Denominator columns between 2021-2024 and 2025;
# using pmin(v4, v5) as numerator and pmax(v4, v5) as denominator resolves this cleanly.
parse_teen_block <- function(block_list, tbl_name, age_cohort) {
  map_dfr(block_list, function(item) {
    map_dfr(item$rows, function(r) {
      v4 <- suppressWarnings(as.numeric(gsub(",", "", as.character(r[[4]]))))
      v5 <- suppressWarnings(as.numeric(gsub(",", "", as.character(r[[5]]))))
      num <- ifelse(!is.na(v4) & !is.na(v5), pmin(v4, v5), v4)
      den <- ifelse(!is.na(v4) & !is.na(v5), pmax(v4, v5), v5)
      tibble(
        source_table = tbl_name,
        selected_lhd = as.character(item$selected_lhd),
        lhd_cell     = as.character(r[[2]]),
        age_raw      = age_cohort,
        year         = suppressWarnings(as.integer(r[[3]])),
        vaccine_dose = as.character(r[[1]]),
        numerator    = num,
        denominator  = den,
        percent      = suppressWarnings(as.numeric(gsub("[%,]", "", as.character(r[[6]]))))
      )
    })
  }) %>% distinct()
}

df_teen_hpv    <- parse_teen_block(payload$teen_hpv,    "USIISTeenHPVTable",    "12-17 Years")
df_teen_other  <- parse_teen_block(payload$teen_other,  "USIISTeenOtherTable",  "12-17 Years")
df_teen_mening <- parse_teen_block(payload$teen_mening, "USIISTeenMeningTable", "16-17 Years")

# Parse 3: Adult USIIS (`AdultTable`: rn | DISTRICT | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 | keepatbottom)
adult_years <- 2019:2025
df_adult_all <- map_dfr(payload$adult, function(item) {
  imm <- as.character(item$immunization)
  ag_lbl <- ifelse(imm == "Zoster", ">=50 Years", ">=19 Years")
  map_dfr(item$rows, function(r) {
    dist_nm <- as.character(r[[2]])
    vals <- vapply(seq_along(adult_years), function(idx) {
      suppressWarnings(as.numeric(gsub("[%,]", "", as.character(r[[idx + 2L]]))))
    }, numeric(1))
    tibble(
      source_table = "AdultTable",
      selected_lhd = dist_nm,
      lhd_cell     = dist_nm,
      age_raw      = ag_lbl,
      year         = adult_years,
      vaccine_dose = imm,
      numerator    = NA_real_,
      denominator  = NA_real_,
      percent      = vals
    )
  })
}) %>% distinct()

df_adult_routine <- df_adult_all %>%
  filter(!grepl("^Influenza", vaccine_dose, ignore.case = TRUE))
df_adult_resp <- df_adult_all %>%
  filter(grepl("^Influenza", vaccine_dose, ignore.case = TRUE))

# Parse 4: Influenza USIIS (`usiischildflutable` <=18 Years & `usiisadultflutable` >=19 Years)
parse_flu_block <- function(block_list, tbl_name, age_cohort) {
  map_dfr(block_list, function(item) {
    map_dfr(item$rows, function(r) {
      tibble(
        source_table = tbl_name,
        selected_lhd = as.character(item$selected_lhd),
        lhd_cell     = as.character(r[[3]]),
        age_raw      = age_cohort,
        year         = suppressWarnings(as.integer(r[[1]])),
        vaccine_dose = as.character(r[[4]]),
        numerator    = NA_real_,
        denominator  = NA_real_,
        percent      = suppressWarnings(as.numeric(gsub("[%,]", "", as.character(r[[5]]))))
      )
    })
  }) %>% distinct()
}

df_flu_child <- parse_flu_block(payload$flu_child, "usiischildflutable", "<=18 Years")
df_flu_adult <- parse_flu_block(payload$flu_adult, "usiisadultflutable", ">=19 Years")

# Save complete raw USIIS tables (retaining all 13 LHDs + State of Utah, compressed .csv.gz)
raw_routine <- bind_rows(df_child_raw, df_teen_hpv, df_teen_other, df_teen_mening, df_adult_routine)
raw_respiratory <- bind_rows(df_flu_child, df_flu_adult, df_adult_resp)

if (nrow(raw_routine) == 0 || nrow(raw_respiratory) == 0) {
  stop("Failed to extract USIIS routine or respiratory rows from Utah dashboard.")
}

vroom::vroom_write(raw_routine, "raw/ut_usiis_routine.csv.gz", delim = ",")
vroom::vroom_write(raw_respiratory, "raw/ut_usiis_respiratory.csv.gz", delim = ",")
cat("Saved raw/ut_usiis_routine.csv.gz:", nrow(raw_routine), "rows\n")
cat("Saved raw/ut_usiis_respiratory.csv.gz:", nrow(raw_respiratory), "rows\n")

# =============================================================================
# Standardize 1: `standard/data_routine.csv.gz`
# =============================================================================
normalize_child_age <- function(a) {
  s <- str_squish(as.character(a))
  s <- gsub("^\u2264\\s*", "<=", s)
  s <- gsub("^<\\s*", "<", s)
  s <- gsub("months$", "Months", s, ignore.case = TRUE)
  s
}

child_vax_map <- c(
  "4:3:1:3:3:1:4" = "iis_7series_rate",
  "\u22654 DTaP"  = "iis_dtap_rate",
  ">=4 DTaP"      = "iis_dtap_rate",
  "\u22653 DTaP"  = "iis_dtap_3dose_rate",
  ">=3 DTaP"      = "iis_dtap_3dose_rate",
  "\u22652 DTaP"  = "iis_dtap_2dose_rate",
  ">=2 DTaP"      = "iis_dtap_2dose_rate",
  "\u22651 DTaP"  = "iis_dtap_1dose_rate",
  ">=1 DTaP"      = "iis_dtap_1dose_rate",
  "\u22653 IPV"   = "iis_polio_rate",
  ">=3 IPV"       = "iis_polio_rate",
  "\u22652 IPV"   = "iis_polio_2dose_rate",
  ">=2 IPV"       = "iis_polio_2dose_rate",
  "\u22651 IPV"   = "iis_polio_1dose_rate",
  ">=1 IPV"       = "iis_polio_1dose_rate",
  "\u22651 MMR"   = "iis_mmr_rate",
  ">=1 MMR"       = "iis_mmr_rate",
  "\u22653 HIB"   = "iis_hib_rate",
  ">=3 HIB"       = "iis_hib_rate",
  "\u22652 HIB"   = "iis_hib_2dose_rate",
  ">=2 HIB"       = "iis_hib_2dose_rate",
  "\u22651 HIB"   = "iis_hib_1dose_rate",
  ">=1 HIB"       = "iis_hib_1dose_rate",
  "\u22653 Hep B" = "iis_hepb_rate",
  ">=3 Hep B"     = "iis_hepb_rate",
  "\u22652 Hep B" = "iis_hepb_2dose_rate",
  ">=2 Hep B"     = "iis_hepb_2dose_rate",
  "\u22651 Hep B" = "iis_hepb_1dose_rate",
  ">=1 Hep B"     = "iis_hepb_1dose_rate",
  "1 Varicella"   = "iis_varicella_rate",
  "\u22654 PCV"   = "iis_pcv_rate",
  ">=4 PCV"       = "iis_pcv_rate",
  "\u22653 PCV"   = "iis_pcv_3dose_rate",
  ">=3 PCV"       = "iis_pcv_3dose_rate",
  "\u22652 PCV"   = "iis_pcv_2dose_rate",
  ">=2 PCV"       = "iis_pcv_2dose_rate",
  "\u22651 PCV"   = "iis_pcv_1dose_rate",
  ">=1 PCV"       = "iis_pcv_1dose_rate"
)

std_child <- df_child_raw %>%
  mutate(
    geography = map_ut_fips(selected_lhd),
    time = sprintf("%04d-12-31", year),
    age = normalize_child_age(age_raw),
    measure = unname(child_vax_map[str_squish(vaccine_dose)]),
    val = round(percent, 2)
  ) %>%
  filter(!is.na(geography), !is.na(year), !is.na(measure)) %>%
  select(geography, time, age, measure, val)

# Teen USIIS long measures (rates, counts, and denominators)
teen_all <- bind_rows(df_teen_hpv, df_teen_other, df_teen_mening) %>%
  mutate(
    geography = map_ut_fips(selected_lhd),
    time = sprintf("%04d-12-31", year),
    age = age_raw,
    vd = str_squish(vaccine_dose)
  ) %>%
  filter(!is.na(geography), !is.na(year))

teen_rate_map <- c(
  "1+ HPV - Females and males"          = "iis_hpv_1dose_rate",
  "1+ HPV - Females"                    = "iis_hpv_1dose_female_rate",
  "1+ HPV - Males"                      = "iis_hpv_1dose_male_rate",
  "HPV Up to date* - Females and males" = "iis_hpv_rate",
  "HPV Up to date* - Females"           = "iis_hpv_female_rate",
  "HPV Up to date* - Males"             = "iis_hpv_male_rate",
  "1+ MenACWY"                          = "iis_meningococcal_rate",
  "1+ Tdap vaccine"                     = "iis_tdap_rate",
  "1+ varicella vaccine"                = "iis_varicella_rate",
  "2+ varicella vaccine"                = "iis_varicella_2dose_rate",
  "2+ MenACWY"                          = "iis_meningococcal_2dose_rate",
  "1+ MenB"                             = "iis_menb_rate"
)

teen_cnt_map <- sub("_rate$", "_count", teen_rate_map)

std_teen_rates <- teen_all %>%
  mutate(measure = unname(teen_rate_map[vd]), val = round(percent, 2)) %>%
  filter(!is.na(measure)) %>%
  select(geography, time, age, measure, val)

std_teen_cnts <- teen_all %>%
  mutate(measure = unname(teen_cnt_map[vd]), val = numerator) %>%
  filter(!is.na(measure), !is.na(val)) %>%
  select(geography, time, age, measure, val)

std_teen_pops <- bind_rows(
  teen_all %>%
    filter(vd %in% c("1+ HPV - Females and males", "1+ MenACWY", "2+ MenACWY", "1+ MenB")) %>%
    transmute(geography, time, age, measure = "iis_teen_pop", val = denominator),
  teen_all %>%
    filter(vd %in% c("1+ HPV - Females", "HPV Up to date* - Females")) %>%
    transmute(geography, time, age, measure = "iis_hpv_female_pop", val = denominator),
  teen_all %>%
    filter(vd %in% c("1+ HPV - Males", "HPV Up to date* - Males")) %>%
    transmute(geography, time, age, measure = "iis_hpv_male_pop", val = denominator)
) %>%
  filter(!is.na(val))

# Adult USIIS routine measures
adult_vax_map <- c(
  "Hep A"        = "iis_hepa_rate",
  "Hep B"        = "iis_hepb_rate",
  "HPV"          = "iis_hpv_rate",
  "Pneumococcal" = "iis_pneumococcal_rate",
  "Tdap"         = "iis_tdap_rate",
  "Zoster"       = "iis_zoster_rate"
)

std_adult_routine <- df_adult_routine %>%
  mutate(
    geography = map_ut_fips(selected_lhd),
    time = sprintf("%04d-12-31", year),
    age = age_raw,
    measure = unname(adult_vax_map[str_squish(vaccine_dose)]),
    val = round(percent, 2)
  ) %>%
  filter(!is.na(geography), !is.na(year), !is.na(measure)) %>%
  select(geography, time, age, measure, val)

data_routine <- bind_rows(
  std_child, std_teen_rates, std_teen_cnts, std_teen_pops, std_adult_routine
) %>%
  filter(!is.na(val)) %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(val), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_routine, "standard/data_routine.csv.gz", delim = ",")
cat("Saved standard/data_routine.csv.gz:", nrow(data_routine), "rows x", ncol(data_routine), "cols\n")

# =============================================================================
# Standardize 2: `standard/data_respiratory.csv.gz`
# =============================================================================
resp_vax_map <- c(
  "Had a flu shot last flu season" = "iis_flu_rate",
  "Influenza, seasonal"            = "iis_flu_rate",
  "Ever received a flu shot"       = "iis_flu_ever_rate",
  "Influenza, ever"                = "iis_flu_ever_rate"
)

data_respiratory <- raw_respiratory %>%
  mutate(
    geography = map_ut_fips(selected_lhd),
    time = sprintf("%04d-12-31", year),
    age = age_raw,
    measure = unname(resp_vax_map[str_squish(vaccine_dose)]),
    val = round(percent, 2)
  ) %>%
  filter(!is.na(geography), !is.na(year), !is.na(measure), !is.na(val)) %>%
  group_by(geography, time, age, measure) %>%
  summarise(val = first(val), .groups = "drop") %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  arrange(geography, time, age)

vroom::vroom_write(data_respiratory, "standard/data_respiratory.csv.gz", delim = ",")
cat("Saved standard/data_respiratory.csv.gz:", nrow(data_respiratory), "rows x", ncol(data_respiratory), "cols\n")

raw_state <- list(
  routine_rows = nrow(raw_routine),
  resp_rows    = nrow(raw_respiratory),
  routine_hash = digest::digest(raw_routine),
  resp_hash    = digest::digest(raw_respiratory)
)
process$standard_state <- NULL
if (!identical(process$raw_state, raw_state)) {
  process$raw_state <- raw_state
  dcf::dcf_process_record(updated = process)
}
cat("Utah USIIS ingestion complete!\n")
