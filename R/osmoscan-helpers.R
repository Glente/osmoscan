# Parsing and analysis helpers for Lorrca Osmoscan CSV exports.
# Kept free of Shiny dependencies so they can be unit-tested directly.

# Column names used by the O/EI measurement block of Lorrca exports.
# readr sanitises "O." -> "O." ; the raw header may also be "O" or "Osm".
.OSM_COLUMNS <- c("O", "EI")

#' Resolve the decimal/locale format of a CSV file.
#' @param fmt One of "EU" or "US"/"UK".
#' @return Character scalar: "read_csv2" or "read_csv".
read_fn_for_format <- function(fmt) {
  fmt <- match.arg(fmt, c("EU", "US", "UK"))
  if (fmt == "EU") "read_csv2" else "read_csv"
}

#' Find the 1-based line index of the first line containing "#".
#' This marks the start of the O/EI measurement block in Lorrca exports.
#' @param lines Character vector of file lines.
#' @return Integer scalar line index, or NA if none found.
find_marker_line <- function(lines) {
  hits <- str_which(lines, "#")
  if (length(hits) == 0) NA_integer_ else hits[[1]]
}

#' Read the header parameter block (everything before the "#" marker).
#' Returns a 2-column data frame: parameter, value.
#' @param path CSV file path.
#' @param fmt "EU" or "US"/"UK".
#' @param marker_line Integer line index of "#" (optional; recomputed if missing).
#' @return data.frame with columns parameter, value (both character).
read_osmoscan_info <- function(path, fmt = "EU", marker_line = NULL) {
  if (is.null(marker_line)) {
    marker_line <- find_marker_line(read_lines(path))
  }
  if (is.na(marker_line) || marker_line <= 1) {
    return(data.frame(parameter = character(), value = character(),
                      stringsAsFactors = FALSE))
  }
  fn <- match.fun(read_fn_for_format(fmt))
  fn(path, n_max = marker_line - 1, col_names = c("parameter", "value"),
     show_col_types = FALSE)
}

#' Read the 7-row ektacytometry summary block immediately above the "#" marker.
#' Rows are, in order: EImin, Omin, EImax, Omax, EIhyper, Ohyper, Area.
#' @inheritParams read_osmoscan_info
#' @return data.frame with columns parameter, value.
read_osmoscan_ekta <- function(path, fmt = "EU", marker_line = NULL) {
  if (is.null(marker_line)) {
    marker_line <- find_marker_line(read_lines(path))
  }
  if (is.na(marker_line) || marker_line < 8) {
    return(data.frame(parameter = character(), value = character(),
                      stringsAsFactors = FALSE))
  }
  fn <- match.fun(read_fn_for_format(fmt))
  fn(path, skip = marker_line - 8, n_max = 7,
     col_names = c("parameter", "value"), show_col_types = FALSE)
}

#' Canonical names for the 7 ektacytometry summary rows, in order.
EKTA_NAMES <- c("EImin", "Omin", "EImax", "Omax", "EIhyper", "Ohyper", "Area")

#' Read the O/EI measurement block (everything after the "#" marker).
#' Filters to the clinically meaningful osmolality window (100-600 mOsm/kg)
#' and drops rows with missing values.
#' @inheritParams read_osmoscan_info
#' @return data.frame with columns O, EI (numeric), sorted by O.
read_osmoscan_curve <- function(path, fmt = "EU", marker_line = NULL) {
  if (is.null(marker_line)) {
    marker_line <- find_marker_line(read_lines(path))
  }
  if (is.na(marker_line)) {
    return(data.frame(O = numeric(), EI = numeric()))
  }
  fn <- match.fun(read_fn_for_format(fmt))
  df <- fn(path, skip = marker_line - 1, show_col_types = FALSE)
  df <- normalise_column_names(df)
  validate_curve_columns(df)
  df <- df[complete.cases(df$O, df$EI), , drop = FALSE]
  df <- df[df$O >= 100 & df$O <= 600, , drop = FALSE]
  df <- df[order(df$O), , drop = FALSE]
  df
}

#' Map Lorrca column variants to canonical names.
#' Handles "O.", "O", "Osm" -> "O".
normalise_column_names <- function(df) {
  nm <- names(df)
  nm <- gsub("^O[.]*$", "O", nm)     # "O.", "O" -> "O"
  nm <- gsub("^Osm$", "O", nm)
  names(df) <- nm
  df
}

#' Ensure the curve data frame has O and EI columns; error clearly if not.
validate_curve_columns <- function(df) {
  missing <- setdiff(.OSM_COLUMNS, names(df))
  if (length(missing) > 0) {
    stop("CSV is missing required column(s): ",
         paste(missing, collapse = ", "),
         ". Found columns: ", paste(names(df), collapse = ", "),
         call. = FALSE)
  }
  invisible(TRUE)
}

#' Extract a named numeric vector of ektacytometry parameters.
#' Returns NA for any value that cannot be parsed as numeric.
#' @inheritParams read_osmoscan_info
#' @return Named numeric vector: EImin, Omin, EImax, Omax, EIhyper, Ohyper, Area.
ekta_params <- function(path, fmt = "EU", marker_line = NULL) {
  ek <- read_osmoscan_ekta(path, fmt, marker_line)
  vals <- suppressWarnings(as.numeric(ek$value))
  names(vals) <- EKTA_NAMES
  vals
}

#' Extract the patient/sample name from the info block.
#' Robustly looks up by the known parameter label, falling back to row 14.
#' @inheritParams read_osmoscan_info
#' @return Character scalar (NA if not found).
sample_name <- function(path, fmt = "EU", marker_line = NULL) {
  info <- read_osmoscan_info(path, fmt, marker_line)
  nm <- lookup_info(info, c("Sample", "Name", "Patient", "Sample name"))
  if (is.na(nm) && nrow(info) >= 14) nm <- as.character(info$value[14])
  nm
}

#' Extract the sample date from the info block.
#' Looks up by label, falling back to row 13.
#' @inheritParams read_osmoscan_info
#' @return Character scalar (NA if not found).
sample_date <- function(path, fmt = "EU", marker_line = NULL) {
  info <- read_osmoscan_info(path, fmt, marker_line)
  dt <- lookup_info(info, c("Date", "Sample date", "Run date"))
  if (is.na(dt) && nrow(info) >= 13) dt <- as.character(info$value[13])
  dt
}

#' Look up a value from the info block by parameter label (case-insensitive),
#' trying candidate labels in order.
lookup_info <- function(info, candidates) {
  if (is.null(info) || nrow(info) == 0) return(NA_character_)
  param_lower <- tolower(trimws(info$parameter))
  for (cand in candidates) {
    idx <- which(param_lower == tolower(trimws(cand)))
    if (length(idx) > 0) return(as.character(info$value[idx[1]]))
  }
  NA_character_
}

#' Compute the numerical derivative dEI/dOsm of a curve.
#' Uses a simple first-order finite difference; endpoints use forward/backward diff.
#' @param df data.frame with columns O, EI.
#' @return data.frame with columns O, dEI (midpoints of O).
curve_derivative <- function(df) {
  if (nrow(df) < 2) return(data.frame(O = numeric(), dEI = numeric()))
  o <- df$O
  ei <- df$EI
  dom <- diff(o)
  dei <- diff(ei)
  # Avoid divide-by-zero on duplicate O values.
  dom[dom == 0] <- NA
  d <- dei / dom
  data.frame(O = (o[-1] + o[-length(o)]) / 2, dEI = d)
}

#' Normalise EI to EImax so curves of differing amplitude overlay.
#' @param df data.frame with column EI.
#' @return data.frame with EI replaced by EI / max(EI).
normalise_curve <- function(df) {
  if (nrow(df) == 0) return(df)
  emax <- max(df$EI, na.rm = TRUE)
  if (is.na(emax) || emax == 0) return(df)
  df$EI <- df$EI / emax
  df
}

#' Published reference ranges for osmoscan parameters in healthy adults.
#' Used for shading / flagging; sourced from standard Lorrca reference values.
#' Values are approximate central ranges and should be validated locally.
OSMOSCAN_REFERENCE <- list(
  Omin   = c(140, 160),
  Omax   = c(380, 410),
  Ohyper = c(445, 470)
)

#' Compute the difference between a patient's parameters and a control.
#' @param patient Named numeric vector of ektacytometry params.
#' @param control Named numeric vector of ektacytometry params.
#' @return data.frame with columns parameter, patient, control, delta.
delta_vs_control <- function(patient, control) {
  common <- intersect(names(patient), names(control))
  patient <- patient[common]
  control <- control[common]
  data.frame(
    parameter = common,
    patient = as.numeric(patient),
    control = as.numeric(control),
    delta = as.numeric(patient) - as.numeric(control),
    stringsAsFactors = FALSE
  )
}
