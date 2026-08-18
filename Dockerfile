FROM rocker/shiny:latest

# System dependencies (nothing extra needed beyond what rocker/shiny provides).
# Install R packages declared in DESCRIPTION + local helper sourcing.
RUN R -e "install.packages(c('readr','plotly','magrittr','stringr','testthat'))"

COPY . /srv/shiny-server/osmoscan/

# Ensure correct permissions for the Shiny server.
RUN chown -R shiny:shiny /srv/shiny-server/osmoscan

# Run on the default Shiny port.
EXPOSE 3838

CMD ["/usr/bin/shiny-server"]
