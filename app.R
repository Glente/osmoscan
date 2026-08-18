# Ektacytometry: Osmoscan
# Analytic Shiny app for CSV files from the Lorrca Osmoscan test.
#
# Source helpers are in R/ so they can be unit-tested without Shiny.
# Packages are declared in DESCRIPTION; install them before running:
#   install.packages(c("shiny", "readr", "plotly", "magrittr", "stringr"))

library(shiny)
library(readr)
library(plotly)
library(magrittr)
library(stringr)

# Load local helpers (RStudio's shinyApp auto-sources R/ in some setups, but
# be explicit so the app also runs via shiny::runApp() and shinyapps.io).
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

DEBUG <- isTRUE(Sys.getenv("OSMOSCAN_DEBUG") != "")
N_FILES <- 5  # number of file slots offered in the UI

# Palette for up to N files; cycles if more are added.
FILE_COLORS <- c("blue", "red", "darkgreen", "purple", "orange", "brown")

# ---- UI ----------------------------------------------------------------------

ui <- pageWithSidebar(
  headerPanel("Ektacytometry: Osmoscan"),

  sidebarPanel(
    h3("Files"),
    lapply(1:N_FILES, function(i) osmoscanFileUI(paste0("file", i), paste0("File ", i))),

    h3("Options"),
    checkboxInput("lines", "Reference lines", value = TRUE),
    checkboxInput("annotations", "Annotations", value = TRUE),
    checkboxInput("derivative", "Derivative (dEI/dOsm)", value = FALSE),
    checkboxInput("normalized", "Normalized overlay (EI/EImax)", value = FALSE),
    checkboxInput("ref_ranges", "Reference-range shading", value = FALSE),

    radioButtons("format", "CSV format",
                 c("EU" = "EU", "US/UK" = "US"), selected = "EU", inline = TRUE),
    radioButtons("image", "Image save format",
                 choices = c(png = "png", jpeg = "jpeg", svg = "svg"),
                 selected = "png", inline = TRUE),

    if (DEBUG) actionButton("browser", "Debug")
  ),

  mainPanel(
    tabsetPanel(
      tabPanel("Plot",
               plotlyOutput("plot"),
               tags$hr(),
               icon("hospital"),
               HTML("<i>Andreas Glenthøj, Danish Center for Hemoglobinopathies<br></i>"),
               icon("envelope"),
               tags$a(href = "mailto:andreas.glenthoej@regionh.dk",
                      "andreas.glenthoej@regionh.dk"),
               HTML("<br>"),
               icon("github"),
               tags$a(href = "https://github.com/Glente/osmoscan", "Github")
      ),
      tabPanel("Table: Info",
               lapply(1:N_FILES, function(i) {
                 tagList(h2(textOutput(paste0("file", i, "_name"))),
                         tableOutput(paste0("file", i, "_info")))
               })
      ),
      tabPanel("Table: Values",
               lapply(1:N_FILES, function(i) {
                 tableOutput(paste0("file", i, "_values"))
               })
      ),
      tabPanel("Delta vs Control", tableOutput("delta_table"))
    )
  )
)

# ---- Server ------------------------------------------------------------------

server <- function(input, output, session) {
  fmt <- reactive({ input$format })

  # Instantiate one module per file slot.
  files <- lapply(1:N_FILES, function(i) {
    osmoscanFileServer(paste0("file", i), fmt)
  })

  if (DEBUG) {
    observeEvent(input$browser, { browser() })
  }

  # Per-file info name + table outputs (handles EU/US correctly via the module).
  for (i in 1:N_FILES) {
    local({
      fi <- files[[i]]
      idx <- i
      output[[paste0("file", idx, "_name")]] <- renderText({ fi$name() })
      output[[paste0("file", idx, "_info")]] <- renderTable({
        fi$info()
      })
      output[[paste0("file", idx, "_values")]] <- renderTable({
        fi$curve()
      })
    })
  }

  # ---- Plot ------------------------------------------------------------------

  output$plot <- renderPlotly({
    fs <- files
    has_curve <- vapply(fs, function(f) {
      tryCatch(!is.null(f$curve()) && nrow(f$curve()) > 0, error = function(e) FALSE)
    }, logical(1))
    if (!any(has_curve)) return(plotly_empty())

    fig <- plot_ly(type = "scatter", mode = "lines")

    for (i in seq_along(fs)) {
      if (!has_curve[[i]]) next
      cv <- fs[[i]]$curve()
      cv_plot <- if (isTRUE(input$normalized)) normalise_curve(cv) else cv
      fig <- fig %>% add_trace(
        data = cv_plot, x = ~O, y = ~EI,
        name = fs[[i]]$legend(),
        color = I(FILE_COLORS[((i - 1) %% length(FILE_COLORS)) + 1])
      )
    }

    y_label <- if (isTRUE(input$normalized)) "EI / EImax" else "EI"
    y_range <- if (isTRUE(input$normalized)) c(0, 1.05) else c(0, 0.650)

    # Reference-range shading.
    if (isTRUE(input$ref_ranges)) {
      shapes <- lapply(names(OSMOSCAN_REFERENCE), function(param) {
        rng <- OSMOSCAN_REFERENCE[[param]]
        list(type = "rect", xref = "x", yref = "paper",
             x0 = rng[1], x1 = rng[2], y0 = 0, y1 = 1,
             fillcolor = "grey", opacity = 0.08, line = list(width = 0))
      })
      fig <- fig %>% layout(shapes = shapes)
    }

    # Derivative traces on a secondary axis.
    if (isTRUE(input$derivative)) {
      for (i in seq_along(fs)) {
        if (!has_curve[[i]]) next
        d <- curve_derivative(fs[[i]]$curve())
        if (nrow(d) == 0) next
        fig <- fig %>% add_trace(
          data = d, x = ~O, y = ~dEI,
          name = paste(fs[[i]]$legend(), "(dEI/dOsm)"),
          yaxis = "y2", opacity = 0.5,
          color = I(FILE_COLORS[((i - 1) %% length(FILE_COLORS)) + 1])
        )
      }
      fig <- fig %>% layout(
        yaxis2 = list(overlaying = "y", side = "right",
                      title = "dEI/dOsm", showgrid = FALSE)
      )
    }

    fig <- fig %>% layout(
      xaxis = list(title = "Osmolality (mOsm/kg)", range = c(100, 550)),
      yaxis = list(title = y_label, range = y_range),
      showlegend = TRUE
    )

    # Reference lines + annotations for ALL loaded files (previously file 1 only).
    for (i in seq_along(fs)) {
      if (!has_curve[[i]]) next
      p <- fs[[i]]$params()
      if (is.null(p) || length(p) < 7) next
      col <- FILE_COLORS[((i - 1) %% length(FILE_COLORS)) + 1]
      if (isTRUE(input$lines)) fig <- add_param_segments(fig, p, col)
      if (isTRUE(input$annotations)) fig <- add_param_annotations(fig, p, col)
    }

    # Image export config.
    first_name <- fs[[1]]$name()
    fig <- fig %>% config(toImageButtonOptions = list(
      format = input$image,
      filename = if (is.na(first_name)) "osmoscan" else first_name,
      scale = 4, width = 800, height = 600
    ))

    fig
  })

  # ---- Delta vs Control (file 1 patient vs file 2 control) ------------------

  output$delta_table <- renderTable({
    p <- files[[1]]$params()
    c <- files[[2]]$params()
    if (is.null(p) || is.null(c)) return(data.frame())
    delta_vs_control(p, c)
  }, rownames = FALSE)
}

# ---- Plot helpers (server-side) ----------------------------------------------

#' Add dotted reference segments for Omin/Omax/Ohyper on a single file.
add_param_segments <- function(fig, p, col) {
  fig %>%
    add_segments(x = 0, xend = p["Omin"], y = p["EImin"], yend = p["EImin"],
                 showlegend = FALSE, line = list(color = I(col), dash = "dot", width = 1)) %>%
    add_segments(x = p["Omin"], xend = p["Omin"], y = 0, yend = p["EImin"],
                 showlegend = FALSE, line = list(color = I(col), dash = "dot", width = 1)) %>%
    add_segments(x = 0, xend = p["Omax"], y = p["EImax"], yend = p["EImax"],
                 showlegend = FALSE, line = list(color = I(col), dash = "dot", width = 1)) %>%
    add_segments(x = p["Omax"], xend = p["Omax"], y = 0, yend = p["EImax"],
                 showlegend = FALSE, line = list(color = I(col), dash = "dot", width = 1)) %>%
    add_segments(x = 0, xend = p["Ohyper"], y = p["EIhyper"], yend = p["EIhyper"],
                 showlegend = FALSE, line = list(color = I(col), dash = "dot", width = 1)) %>%
    add_segments(x = p["Ohyper"], xend = p["Ohyper"], y = 0, yend = p["EIhyper"],
                 showlegend = FALSE, line = list(color = I(col), dash = "dot"))
}

#' Add value annotations for Omin/Omax/Ohyper + Area for a single file.
#' Fixes the previous bug where the Ohyper annotation was labelled "Omax".
add_param_annotations <- function(fig, p, col) {
  fig %>%
    add_annotations(x = p["Omin"], y = p["EImin"], text = paste("EImin =", p["EImin"]),
                    xref = "x", yref = "y", showarrow = TRUE, arrowhead = 4,
                    arrowsize = 0.5, ax = 60, ay = 0) %>%
    add_annotations(x = p["Omin"], y = p["EImin"], text = paste("Omin =", p["Omin"]),
                    xref = "x", yref = "y", showarrow = TRUE, arrowhead = 4,
                    arrowsize = 0.5, ax = 0, ay = 20) %>%
    add_annotations(x = p["Omax"], y = p["EImax"], text = paste("EImax =", p["EImax"]),
                    xref = "x", yref = "y", showarrow = TRUE, arrowhead = 4,
                    arrowsize = 0.5, ax = 100, ay = 0) %>%
    add_annotations(x = p["Omax"], y = p["EImax"], text = paste("Omax =", p["Omax"]),
                    xref = "x", yref = "y", showarrow = TRUE, arrowhead = 4,
                    arrowsize = 0.5, ax = 0, ay = 20) %>%
    add_annotations(x = p["Ohyper"], y = p["EIhyper"], text = paste("EIhyper =", p["EIhyper"]),
                    xref = "x", yref = "y", showarrow = TRUE, arrowhead = 4,
                    arrowsize = 0.5, ax = 70, ay = 0) %>%
    add_annotations(x = p["Ohyper"], y = p["EIhyper"], text = paste("Ohyper =", p["Ohyper"]),
                    xref = "x", yref = "y", showarrow = TRUE, arrowhead = 4,
                    arrowsize = 0.5, ax = 0, ay = 20) %>%
    add_annotations(x = p["Omax"], y = p["EImax"] * 2 / 5, text = paste("Area =", p["Area"]),
                    xref = "x", yref = "y", showarrow = FALSE, ax = 0, ay = 20)
}

shinyApp(ui, server)
