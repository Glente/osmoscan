# Shiny module for a single Osmoscan file input + its derived data.
# Replaces the previous file1/file2/file3 copy-paste. Adding a file is now
# just one more call to osmoscanFileUI / osmoscanFileServer.

osmoscanFileUI <- function(id, label = "File") {
  ns <- NS(id)
  tagList(
    fileInput(ns("file"), paste0("Choose ", label, " (CSV)"),
              multiple = FALSE,
              accept = c("text/csv",
                         "text/comma-separated-values,text/plain",
                         ".csv")),
    textInput(ns("legend"), paste0("Description ", label), label),
    tags$hr()
  )
}

osmoscanFileServer <- function(id, fmt) {
  moduleServer(id, function(input, output, session) {
    # Single read of the file; everything else derives from this.
    curve <- reactive({
      req(input$file)
      fmt_val <- fmt()
      result <- tryCatch(
        read_osmoscan_curve(input$file$datapath, fmt_val),
        error = function(e) e
      )
      if (inherits(result, "error")) {
        validate(need(FALSE, paste0("Could not parse file: ", conditionMessage(result))))
      }
      result
    })

    params <- reactive({
      req(input$file)
      fmt_val <- fmt()
      tryCatch(
        ekta_params(input$file$datapath, fmt_val),
        error = function(e) NULL
      )
    })

    info <- reactive({
      req(input$file)
      fmt_val <- fmt()
      read_osmoscan_info(input$file$datapath, fmt_val)
    })

    name <- reactive({
      req(input$file)
      tryCatch(sample_name(input$file$datapath, fmt()),
               error = function(e) NA_character_)
    })

    date <- reactive({
      req(input$file)
      tryCatch(sample_date(input$file$datapath, fmt()),
               error = function(e) NA_character_)
    })

    legend <- reactive({ input$legend })

    list(
      curve = curve,
      params = params,
      info = info,
      name = name,
      date = date,
      legend = legend
    )
  })
}
