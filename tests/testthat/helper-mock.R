# Test helper: generate a synthetic Lorrca Osmoscan CSV export for testing.
# Produces a header block (parameter,value), the 7-row ektacytometry summary,
# and the O/EI measurement block introduced by a line starting with "#".

#' Write a mock Osmoscan CSV file (EU or US decimal format).
#' @param path Output file path.
#' @param fmt "EU" (semicolon + comma decimal) or "US" (comma + dot decimal).
#' @param eimin,eimax,eihyper,omin,omax,ohyper,area Numeric summary values.
#' @param n_points Number of O/EI measurement points.
#' @return Invisible path.
write_mock_osmoscan <- function(path, fmt = "EU",
                                eimin = 0.10, eimax = 0.50, eihyper = 0.25,
                                omin = 150, omax = 400, ohyper = 460,
                                area = 180, n_points = 60,
                                sample_name = "Test Patient",
                                sample_date = "2023-01-01") {
  sep <- if (fmt == "EU") ";" else ","
  dec <- if (fmt == "EU") "," else "."

  fmt_num <- function(x) {
    gsub("\\.", dec, format(x, scientific = FALSE, nsmall = 2))
  }

  # Header parameter block (14 rows, enough for the positional fallbacks).
  header <- data.frame(
    parameter = c("Instrument", "Serial", "Operator", "Method", "Mode",
                  "Temperature", "Sample", "Name", "Patient", "Sample name",
                  "Sample date", "Run date", "Date", "Sample"),
    value = c("Lorrca", "SN001", "Op", "Osmoscan", "Ext", "37",
              sample_name, sample_name, sample_name, sample_name,
              sample_date, sample_date, sample_date, sample_name),
    stringsAsFactors = FALSE
  )

  # Ektacytometry summary block (7 rows, in EKTA_NAMES order).
  ekta <- data.frame(
    parameter = c("EImin", "Omin", "EImax", "Omax", "EIhyper", "Ohyper", "Area"),
    value = c(eimin, omin, eimax, omax, eihyper, ohyper, area),
    stringsAsFactors = FALSE
  )

  # Measurement block: a smooth-ish EI curve over [100, 600].
  osm <- seq(100, 600, length.out = n_points)
  # Toy curve: peaks near omax, dips below eimin at the tails.
  ei <- eimin + (eimax - eimin) * exp(-((osm - omax) / 90)^2)
  ei[osm > ohyper] <- eihyper + (eimax - eihyper) *
    exp(-((osm[osm > ohyper] - ohyper) / 30)^2)
  curve_df <- data.frame(O = osm, EI = ei)

  write_lines(
    c(
      paste0(header$parameter, sep, header$value),
      paste0(ekta$parameter, sep, fmt_num(ekta$value)),
      "#",
      paste0("O", sep, "EI"),
      paste0(fmt_num(curve_df$O), sep, fmt_num(curve_df$EI))
    ),
    path
  )
  invisible(path)
}
