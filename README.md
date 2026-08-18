# osmoscan
Analytic software for csv files from the Lorrca Osmoscan test

It runs in R Shiny and requires:
1) R (https://cran.r-project.org/bin/windows/base/)
2) RStudio (https://rstudio.com/products/rstudio/download/) (optional but recommended)

## Running the app

Install the required packages once:

```r
install.packages(c("shiny", "readr", "plotly", "magrittr", "stringr"))
```

Then run `app.R` in RStudio, or from R:

```r
shiny::runApp(".")
```

The previous on-launch `install.packages()` has been removed; packages are
declared in `DESCRIPTION` and should be installed beforehand.

## Project structure

- `app.R` — Shiny UI + server
- `R/osmoscan-helpers.R` — CSV parsing and analysis functions (no Shiny deps)
- `R/osmoscan-module.R` — Shiny module for a single file input
- `tests/` — unit tests (testthat) for the parsing logic
- `Dockerfile` — container image for deployment

## Deploying

### shinyapps.io
Publish from RStudio (Publish button). Dependencies come from `DESCRIPTION`,
so no on-launch package installation is needed.

### Docker
```bash
docker build -t osmoscan .
docker run -p 3838:3838 osmoscan
# open http://localhost:3838/osmoscan
```

## Testing
```r
testthat::test_dir("tests/testthat")
```

## Features
- Load and compare up to 5 Osmoscan CSV files (EU or US/UK decimal format)
- Reference lines and value annotations for all loaded files
- Derivative plot (dEI/dOsm) on a secondary axis
- Normalized overlay (EI scaled to EImax)
- Reference-range shading for Omin/Omax/Ohyper
- Delta-vs-control comparison table

Comments/suggestions are welcome!

Andreas Glenthøj, Danish Center for Hemoglobinopathies

andreas.glenthoej@regionh.dk
