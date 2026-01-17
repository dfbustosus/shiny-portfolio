# Interactive Data Explorer
# Upload datasets and explore them with dynamic visualizations
#
# Skills demonstrated:
# - File upload handling
# - Dynamic UI generation
# - Multiple visualization types
# - Data filtering and exploration
# - Shiny modules

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(plotly)
library(DT)
library(ggplot2)

# Source modules
source("R/mod_data_upload.R")
source("R/mod_statistics.R")
source("R/mod_visualization.R")

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "Interactive Data Explorer",
  id = "nav",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#3498DB",
    secondary = "#2C3E50",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  # Main exploration panel
  nav_panel(
    title = "Explore",
    icon = bsicons::bs_icon("search"),

    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        data_upload_ui("data_upload")
      ),

      # Main content area
      layout_column_wrap(
        width = 1,
        heights_equal = "row",
        statistics_ui("statistics"),
        visualization_ui("visualization")
      )
    )
  ),

  # Data table panel
  nav_panel(
    title = "Data Table",
    icon = bsicons::bs_icon("table"),

    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Data Preview"),
        div(
          downloadButton("download_csv", "CSV", class = "btn-sm btn-outline-primary me-1"),
          downloadButton("download_rds", "RDS", class = "btn-sm btn-outline-secondary")
        )
      ),
      card_body(
        div(
          class = "mb-3",
          layout_columns(
            col_widths = c(4, 8),
            selectInput(
              "filter_column",
              "Filter by column:",
              choices = NULL
            ),
            uiOutput("filter_value_ui")
          )
        ),
        DTOutput("data_table")
      )
    )
  ),

  # About panel
  nav_panel(
    title = "About",
    icon = bsicons::bs_icon("info-circle"),

    layout_column_wrap(
      width = 1/2,
      card(
        card_header("About This App"),
        card_body(
          h4("Interactive Data Explorer"),
          p("A flexible tool for exploring datasets through summary statistics
            and dynamic visualizations."),
          h5("Features"),
          tags$ul(
            tags$li("Upload CSV files or use built-in sample datasets"),
            tags$li("Automatic column type detection"),
            tags$li("Comprehensive summary statistics"),
            tags$li("7 different visualization types"),
            tags$li("Dynamic filtering and data export")
          )
        )
      ),
      card(
        card_header("Visualization Types"),
        card_body(
          tags$ul(
            tags$li(tags$strong("Histogram"), " - Distribution of numeric variables"),
            tags$li(tags$strong("Scatter Plot"), " - Relationship between two numeric variables"),
            tags$li(tags$strong("Box Plot"), " - Distribution comparison across groups"),
            tags$li(tags$strong("Bar Chart"), " - Counts or sums by category"),
            tags$li(tags$strong("Line Chart"), " - Trends over ordered values"),
            tags$li(tags$strong("Density Plot"), " - Smoothed distribution"),
            tags$li(tags$strong("Correlation Heatmap"), " - Relationships between all numeric columns")
          )
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(
    tags$a(
      bsicons::bs_icon("github"),
      " Source",
      href = "https://github.com",
      target = "_blank",
      class = "nav-link"
    )
  )
)

# ============================================================================
# Server
# ============================================================================

server <- function(input, output, session) {

  # Initialize data upload module - returns reactive data
  data <- data_upload_server("data_upload")

  # Initialize statistics module
  column_info <- statistics_server("statistics", data)

  # Initialize visualization module
  visualization_server("visualization", data)

  # Update filter column choices when data changes
  observeEvent(data(), {
    req(data())
    updateSelectInput(
      session, "filter_column",
      choices = c("No filter" = "", names(data()))
    )
  })

  # Dynamic filter value UI
  output$filter_value_ui <- renderUI({
    req(data(), input$filter_column)

    if (input$filter_column == "") {
      return(NULL)
    }

    col_data <- data()[[input$filter_column]]

    if (is.numeric(col_data)) {
      sliderInput(
        "filter_value",
        "Value range:",
        min = min(col_data, na.rm = TRUE),
        max = max(col_data, na.rm = TRUE),
        value = c(min(col_data, na.rm = TRUE), max(col_data, na.rm = TRUE))
      )
    } else {
      unique_vals <- unique(col_data)
      if (length(unique_vals) <= 20) {
        selectInput(
          "filter_value",
          "Select values:",
          choices = unique_vals,
          selected = unique_vals,
          multiple = TRUE
        )
      } else {
        textInput(
          "filter_value",
          "Search (contains):",
          value = ""
        )
      }
    }
  })

  # Filtered data for table
  filtered_data <- reactive({
    req(data())
    df <- data()

    if (!is.null(input$filter_column) && input$filter_column != "" &&
        !is.null(input$filter_value)) {

      col_data <- df[[input$filter_column]]

      if (is.numeric(col_data)) {
        df <- df[col_data >= input$filter_value[1] &
                 col_data <= input$filter_value[2], ]
      } else if (is.character(input$filter_value) && length(input$filter_value) == 1 &&
                 !input$filter_value %in% unique(col_data)) {
        # Text search mode
        if (input$filter_value != "") {
          df <- df[grepl(input$filter_value, col_data, ignore.case = TRUE), ]
        }
      } else {
        df <- df[col_data %in% input$filter_value, ]
      }
    }

    df
  })

  # Data table output
  output$data_table <- renderDT({
    req(filtered_data())

    datatable(
      filtered_data(),
      options = list(
        pageLength = 25,
        scrollX = TRUE,
        dom = 'Bfrtip',
        columnDefs = list(
          list(className = 'dt-right', targets = "_all")
        )
      ),
      rownames = FALSE,
      class = "display compact"
    )
  })

  # Download handlers
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("data_export_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )

  output$download_rds <- downloadHandler(
    filename = function() {
      paste0("data_export_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")
    },
    content = function(file) {
      saveRDS(filtered_data(), file)
    }
  )
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
