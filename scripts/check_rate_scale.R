#!/usr/bin/env Rscript

if (!dir.exists("data")) {
  stop("Run this script from the state_iis_scrapers repository root.", call. = FALSE)
}
if (!requireNamespace("vroom", quietly = TRUE)) {
  stop("The vroom package is required to scan standardized files.", call. = FALSE)
}

# Low-scale columns whose source scale has not been verified yet. They are
# reported as REVIEW instead of FAIL until checked against the source; remove
# an entry once its ingest is confirmed or fixed.
review_columns <- c(
  "data/iis_ok/standard/data_respiratory.csv.gz|iis_covid_rate",
  "data/iis_va/standard/data.csv.gz|iis_covid_rate",
  "data/iis_va/standard/data.csv.gz|iis_flu_rate"
)

source_dirs <- list.dirs("data", recursive = FALSE, full.names = TRUE)
standard_files <- sort(unlist(lapply(source_dirs, function(source_dir) {
  list.files(
    file.path(source_dir, "standard"),
    pattern = "\\.csv\\.gz$",
    full.names = TRUE
  )
}), use.names = FALSE))

failures <- character()
checked_columns <- 0L

report <- function(level, file, column, details) {
  cat(level, file, "|", column, "|", details, "\n")
}

for (file in standard_files) {
  header <- vroom::vroom(
    file, n_max = 0, show_col_types = FALSE, altrep = FALSE, progress = FALSE
  )
  rate_columns <- grep("_rate$", names(header), value = TRUE)
  if (length(rate_columns) == 0) next

  # Read as text: type guessing from the first rows reads sparse columns as
  # all-NA logicals and silently discards their values.
  values <- vroom::vroom(
    file,
    col_select = tidyselect::all_of(rate_columns),
    col_types = vroom::cols(.default = vroom::col_character()),
    show_col_types = FALSE,
    altrep = FALSE,
    progress = FALSE
  )

  for (column in rate_columns) {
    checked_columns <- checked_columns + 1L
    raw_text <- trimws(values[[column]])
    raw_text[raw_text %in% c("", "NA")] <- NA_character_
    x <- suppressWarnings(as.numeric(raw_text))
    unparsed <- !is.na(raw_text) & is.na(x)
    if (any(unparsed)) {
      report("FAIL", file, column,
             paste0(sum(unparsed), " non-numeric value(s), e.g. '",
                    raw_text[which(unparsed)[1]], "'"))
      failures <- c(failures, paste(file, column, sep = "|"))
      next
    }

    nonfinite <- !is.finite(x) & !is.na(x)
    negative <- is.finite(x) & x < 0
    absurd <- is.finite(x) & x > 1000
    finite_values <- x[is.finite(x)]

    if (any(nonfinite)) {
      report("FAIL", file, column,
             paste(sum(nonfinite), "non-finite value(s)"))
      failures <- c(failures, paste(file, column, sep = "|"))
    }
    if (any(negative)) {
      report("FAIL", file, column,
             paste(sum(negative), "negative value(s); minimum", min(x[negative])))
      failures <- c(failures, paste(file, column, sep = "|"))
    }
    if (any(absurd)) {
      report("FAIL", file, column,
             paste(sum(absurd), "value(s) above 1,000; maximum", max(x[absurd])))
      failures <- c(failures, paste(file, column, sep = "|"))
    }

    if (length(finite_values) == 0) {
      report("REVIEW", file, column, "no finite values to assess")
      next
    }

    maximum <- max(finite_values)
    proportion_like <- maximum <= 2 &&
      mean(finite_values <= 1.5) >= 0.95
    key <- paste(file, column, sep = "|")
    if (proportion_like) {
      if (key %in% review_columns) {
        report("REVIEW", file, column,
               paste0("low-scale column pending source verification; max ", maximum))
      } else {
        report("FAIL", file, column,
               paste0("looks like an unconverted proportion; max ", maximum))
        failures <- c(failures, key)
      }
    }

    over_100 <- finite_values[finite_values > 100]
    if (length(over_100) > 0) {
      report("INFO", file, column,
             paste(length(over_100), "value(s) over 100; maximum", max(over_100)))
    }
  }
}

cat("Checked", length(standard_files), "standard file(s) and",
    checked_columns, "rate column(s);", length(unique(failures)), "failing column(s).\n")
if (length(failures) > 0) {
  quit(status = 1L)
}
