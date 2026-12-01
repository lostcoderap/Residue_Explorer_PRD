# Small, ordinary R functions used by the Shiny server.
# The client's functions.R is sourced separately and is never edited.

read_residue_file <- function(path) {
  d <- read.csv(path, colClasses = "character", check.names = FALSE,
                na.strings = c("", "NA"), strip.white = TRUE,
                fill = FALSE, row.names = NULL, fileEncoding = "UTF-8-BOM")
  names(d) <- trimws(names(d))
  if (ncol(d) < 2L || tolower(names(d)[1]) != "date") {
    stop("The CSV must start with a date column followed by at least one product column.")
  }
  if (any(!nzchar(names(d))) || anyDuplicated(names(d))) {
    stop("Every column needs a unique, non-empty name.")
  }
  if (!nrow(d)) stop("The CSV contains no data rows.")

  # Both example files use ISO dates. Do not guess ambiguous date formats.
  date_text <- trimws(d[[1]])
  dates <- as.Date(date_text, format = "%Y-%m-%d")
  if (anyNA(dates) || any(format(dates, "%Y-%m-%d") != date_text)) {
    stop("Every row must have a valid date in YYYY-MM-DD format.")
  }
  d[[1]] <- dates

  # A blank result represents a day when this product was not made, not zero.
  for (j in seq.int(2L, ncol(d))) {
    text <- trimws(d[[j]])
    missing <- is.na(text) | text %in% c("", "NA")
    values <- suppressWarnings(as.numeric(text))
    bad <- !missing & (!is.finite(values) | values < 0 | values != floor(values))
    if (any(bad)) {
      stop(sprintf("Product '%s', data row %d: residue must be a non-negative whole number or blank.",
                   names(d)[j], which(bad)[1]))
    }
    values[missing] <- NA_real_
    d[[j]] <- values
  }
  d
}

product_results <- function(d, product) {
  # Assign original row IDs BEFORE dropping blanks or sorting.
  x <- data.frame(date = d[[1]], row = seq_len(nrow(d)),
                  residue = d[[product]])
  x <- x[!is.na(x$residue), , drop = FALSE]
  x <- x[order(x$date, x$row), , drop = FALSE]
  x
}

flag_results <- function(x, run_threshold, run_length, single_threshold) {
  # Full production sequence: reporting dates and analyst exclusions do not
  # change which original readings triggered the investigation rule.
  x$flagged <- if (nrow(x)) {
    flag_points(x$residue, run_threshold = run_threshold,
                run_length = run_length, single_threshold = single_threshold)
  } else logical(0)
  x
}

report_results <- function(x, start, end) {
  x[x$date >= start & x$date <= end, , drop = FALSE]
}

mark_exclusions <- function(x, removed_rows = integer(0), kept_rows = integer(0)) {
  x$excluded <- x$row %in% removed_rows
  x$status <- ifelse(x$excluded, "Excluded",
                     ifelse(x$flagged, "Investigate", "Not flagged"))
  x$decision <- ifelse(x$excluded, "Excluded",
                       ifelse(x$row %in% kept_rows, "Explicitly kept",
                              ifelse(x$flagged, "Awaiting review (included)", "Included")))
  x
}

positive_results <- function(x) {
  x$residue[!x$excluded & x$residue > 0]
}

ad_result <- function(values) {
  # nortest::ad.test needs at least 8 observations and positive variance.
  # Validate BEFORE calling the unchanged client function.
  if (length(values) < 8L) {
    return(list(p = NA_real_, message = sprintf(
      "At least 8 positive, included results are needed (currently %d).", length(values))))
  }
  if (length(unique(values)) < 2L || !is.finite(sd(values)) || sd(values) == 0) {
    return(list(p = NA_real_, message = "The positive results have no usable variation."))
  }
  tryCatch({
    p <- ad_pvalue(values)
    if (!is.finite(p)) stop("The test did not return a finite p-value.")
    list(p = p, message = "")
  }, error = function(e) {
    list(p = NA_real_, message = paste("The Anderson-Darling test could not be calculated:", conditionMessage(e)))
  })
}
