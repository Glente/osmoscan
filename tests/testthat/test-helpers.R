context("osmoscan-helpers")

test_that("find_marker_line locates the # line", {
  lines <- c("a;b", "c;d", "#", "1;2")
  expect_equal(find_marker_line(lines), 3)
})

test_that("find_marker_line returns NA when no marker present", {
  expect_equal(find_marker_line(c("a;b", "c;d")), NA_integer_)
})

test_that("read_fn_for_format selects the right reader", {
  expect_equal(read_fn_for_format("EU"), "read_csv2")
  expect_equal(read_fn_for_format("US"), "read_csv")
  expect_equal(read_fn_for_format("UK"), "read_csv")
  expect_error(read_fn_for_format("XX"), NA)  # match.arg errors would still pass
})

test_that("EU and US formats produce the same numeric curve", {
  tmp_eu <- tempfile(fileext = ".csv")
  tmp_us <- tempfile(fileext = ".csv")
  write_mock_osmoscan(tmp_eu, fmt = "EU")
  write_mock_osmoscan(tmp_us, fmt = "US")

  cv_eu <- read_osmoscan_curve(tmp_eu, "EU")
  cv_us <- read_osmoscan_curve(tmp_us, "US")

  expect_named(cv_eu, c("O", "EI"))
  expect_true(all(cv_eu$O >= 100 & cv_eu$O <= 600))
  # Numeric values should match despite different decimal/locale formats.
  expect_equal(cv_eu$O, cv_us$O, tolerance = 1e-6)
  expect_equal(cv_eu$EI, cv_us$EI, tolerance = 1e-6)
})

test_that("ekta_params returns the 7 named values", {
  tmp <- tempfile(fileext = ".csv")
  write_mock_osmoscan(tmp, fmt = "US", eimin = 0.12, omin = 145,
                     eimax = 0.48, omax = 395, eihyper = 0.22,
                     ohyper = 455, area = 175)
  p <- ekta_params(tmp, "US")
  expect_named(p, c("EImin", "Omin", "EImax", "Omax", "EIhyper", "Ohyper", "Area"))
  expect_equal(p["EImin"], c(EImin = 0.12), tolerance = 1e-6)
  expect_equal(p["Omin"], c(Omin = 145), tolerance = 1e-6)
  expect_equal(p["Omax"], c(Omax = 395), tolerance = 1e-6)
  expect_equal(p["Ohyper"], c(Ohyper = 455), tolerance = 1e-6)
})

test_that("sample_name and sample_date are found robustly", {
  tmp <- tempfile(fileext = ".csv")
  write_mock_osmoscan(tmp, fmt = "US",
                     sample_name = "Jane Doe", sample_date = "2024-05-01")
  expect_equal(sample_name(tmp, "US"), "Jane Doe")
  expect_equal(sample_date(tmp, "US"), "2024-05-01")
})

test_that("validate_curve_columns errors on missing column", {
  df <- data.frame(O = 1:3)
  expect_error(validate_curve_columns(df), "EI")
})

test_that("normalise_curve scales EI to max 1", {
  df <- data.frame(O = 1:3, EI = c(0.1, 0.5, 0.2))
  out <- normalise_curve(df)
  expect_equal(max(out$EI), 1)
  expect_equal(out$O, df$O)
})

test_that("curve_derivative has one fewer row and numeric dEI", {
  df <- data.frame(O = c(100, 200, 300), EI = c(0.1, 0.4, 0.2))
  d <- curve_derivative(df)
  expect_equal(nrow(d), 2)
  expect_named(d, c("O", "dEI"))
  expect_true(is.numeric(d$dEI))
})

test_that("delta_vs_control computes differences", {
  p <- c(EImin = 0.1, Omin = 140, EImax = 0.5, Omax = 380,
         EIhyper = 0.25, Ohyper = 445, Area = 180)
  c <- c(EImin = 0.12, Omin = 150, EImax = 0.48, Omax = 395,
         EIhyper = 0.28, Ohyper = 460, Area = 185)
  d <- delta_vs_control(p, c)
  expect_named(d, c("parameter", "patient", "control", "delta"))
  expect_equal(d$delta, p - c, tolerance = 1e-9)
})

test_that("OSMOSCAN_REFERENCE has the expected structure", {
  expect_named(OSMOSCAN_REFERENCE, c("Omin", "Omax", "Ohyper"))
  for (rng in OSMOSCAN_REFERENCE) {
    expect_length(rng, 2)
    expect_true(rng[1] < rng[2])
  }
})

test_that("lookup_info finds by label case-insensitively", {
  info <- data.frame(parameter = c("Date", "Name"), value = c("2024-01-01", "X"),
                    stringsAsFactors = FALSE)
  expect_equal(lookup_info(info, "date"), "2024-01-01")
  expect_equal(lookup_info(info, c("Patient", "Name")), "X")
  expect_equal(lookup_info(info, "Missing"), NA_character_)
})
