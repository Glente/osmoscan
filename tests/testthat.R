library(testthat)

# Source helpers + mock generator the same way tests do.
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

test_check("osmoscan")
