# Test setup: source helpers and provide a temp dir for mock files.
library(testthat)
library(readr)
library(stringr)

# Source helpers the same way app.R does (so tests run without a Shiny session).
for (f in list.files("../../R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}
