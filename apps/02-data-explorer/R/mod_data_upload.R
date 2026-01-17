# Data Upload Module
# Handles file upload and sample dataset selection

library(shiny)

# Sample datasets available in R
SAMPLE_DATASETS <- list(
  "mtcars" = list(
    name = "Motor Trend Cars",
    description = "Fuel consumption and 10 aspects of automobile design for 32 cars",
    loader = function() {
      data <- mtcars
      data$car_name <- rownames(data)
      rownames(data) <- NULL
      data <- data[, c("car_name", names(mtcars))]
      data
    }
  ),
  "iris" = list(
    name = "Iris Flowers",
    description = "Measurements of 150 iris flowers from 3 species",
    loader = function() iris
  ),
  "airquality" = list(
    name = "Air Quality",
    description = "Daily air quality measurements in New York (May-September 1973)",
    loader = function() {
      data <- airquality
      data$Date <- as.Date(paste("1973", data$Month, data$Day, sep = "-"))
      data
    }
  ),
  "diamonds" = list(
    name = "Diamonds (ggplot2)",
    description = "Prices and attributes of ~54,000 diamonds",
    loader = function() {
      if (requireNamespace("ggplot2", quietly = TRUE)) {
        ggplot2::diamonds[sample(nrow(ggplot2::diamonds), 5000), ]
      } else {
        stop("ggplot2 package required for diamonds dataset")
      }
    }
  )
)

# Module UI
data_upload_ui <- function(id) {
  ns <- NS(id)

  card(
    card_header("Data Source"),
    card_body(
      radioButtons(
        ns("source"),
        "Choose data source:",
        choices = c("Sample Dataset" = "sample", "Upload CSV" = "upload"),
        selected = "sample",
        inline = TRUE
      ),

      conditionalPanel(
        condition = sprintf("input['%s'] == 'sample'", ns("source")),
        selectInput(
          ns("sample_dataset"),
          "Select dataset:",
          choices = setNames(
            names(SAMPLE_DATASETS),
            sapply(SAMPLE_DATASETS, function(x) x$name)
          ),
          selected = "mtcars"
        ),
        uiOutput(ns("dataset_description"))
      ),

      conditionalPanel(
        condition = sprintf("input['%s'] == 'upload'", ns("source")),
        fileInput(
          ns("file"),
          "Upload CSV file:",
          accept = c(".csv", ".tsv", "text/csv", "text/tab-separated-values"),
          placeholder = "No file selected"
        ),
        checkboxInput(ns("header"), "File has header row", value = TRUE),
        selectInput(
          ns("separator"),
          "Field separator:",
          choices = c("Comma" = ",", "Semicolon" = ";", "Tab" = "\t"),
          selected = ","
        )
      ),

      hr(),
      verbatimTextOutput(ns("data_summary"))
    )
  )
}

# Module Server
data_upload_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # Reactive value to store the data
    data <- reactiveVal(NULL)

    # Dataset description
    output$dataset_description <- renderUI({
      req(input$sample_dataset)
      desc <- SAMPLE_DATASETS[[input$sample_dataset]]$description
      tags$p(class = "text-muted small", desc)
    })

    # Load sample dataset
    observeEvent(input$sample_dataset, {
      req(input$source == "sample")
      tryCatch({
        loaded_data <- SAMPLE_DATASETS[[input$sample_dataset]]$loader()
        data(loaded_data)
      }, error = function(e) {
        showNotification(
          paste("Error loading dataset:", e$message),
          type = "error"
        )
      })
    }, ignoreNULL = TRUE, ignoreInit = FALSE)

    # Load uploaded file
    observeEvent(input$file, {
      req(input$source == "upload", input$file)
      tryCatch({
        uploaded_data <- read.csv(
          input$file$datapath,
          header = input$header,
          sep = input$separator,
          stringsAsFactors = FALSE
        )
        data(uploaded_data)
        showNotification("File uploaded successfully!", type = "message")
      }, error = function(e) {
        showNotification(
          paste("Error reading file:", e$message),
          type = "error"
        )
        data(NULL)
      })
    })

    # Data summary
    output$data_summary <- renderText({
      req(data())
      df <- data()
      paste0(
        "Rows: ", format(nrow(df), big.mark = ","), "\n",
        "Columns: ", ncol(df), "\n",
        "Numeric columns: ", sum(sapply(df, is.numeric)), "\n",
        "Character columns: ", sum(sapply(df, is.character)), "\n",
        "Factor columns: ", sum(sapply(df, is.factor))
      )
    })

    # Return the data as a reactive
    return(data)
  })
}
