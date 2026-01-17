# Sales Analytics Dashboard
# A comprehensive dashboard demonstrating Shiny modules, plotly, and bslib theming
#
# Skills demonstrated:
# - Shiny modules for reusable components
# - Modern UI with bslib
# - Interactive visualizations with plotly
# - Reactive programming patterns
# - Data filtering and aggregation

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(plotly)
library(DT)

# Source modules and helpers
source("R/data_generator.R")
source("R/mod_kpi_cards.R")
source("R/mod_charts.R")

# Generate data once at startup
sales_data <- generate_sales_data(n_records = 5000)

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "Sales Analytics Dashboard",
  id = "nav",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2C3E50",
    secondary = "#18BC9C",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  # Header with filter controls
  nav_panel(
    title = "Dashboard",
    icon = bsicons::bs_icon("speedometer2"),

    # Filters row
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      fill = FALSE,
      card(
        card_body(
          class = "p-2",
          dateRangeInput(
            "date_range",
            "Date Range",
            start = max(sales_data$order_date) - 90,
            end = max(sales_data$order_date),
            min = min(sales_data$order_date),
            max = max(sales_data$order_date)
          )
        )
      ),
      card(
        card_body(
          class = "p-2",
          selectInput(
            "region",
            "Region",
            choices = c("All Regions" = "", sort(unique(sales_data$region))),
            selected = ""
          )
        )
      ),
      card(
        card_body(
          class = "p-2",
          selectInput(
            "category",
            "Category",
            choices = c("All Categories" = "", sort(unique(sales_data$category))),
            selected = ""
          )
        )
      ),
      card(
        card_body(
          class = "p-2",
          selectInput(
            "channel",
            "Channel",
            choices = c("All Channels" = "", sort(unique(sales_data$channel))),
            selected = ""
          )
        )
      )
    ),

    # KPI Cards
    kpi_cards_ui("kpi"),

    # Charts row 1
    layout_columns(
      col_widths = c(8, 4),
      revenue_trend_ui("revenue_trend"),
      regional_chart_ui("regional")
    ),

    # Charts row 2
    layout_columns(
      col_widths = c(4, 4, 4),
      category_chart_ui("category"),
      top_products_ui("top_products"),
      channel_chart_ui("channel")
    )
  ),

  # Data Table Panel
  nav_panel(
    title = "Data Explorer",
    icon = bsicons::bs_icon("table"),
    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Sales Data"),
        downloadButton("download_data", "Download CSV", class = "btn-sm btn-primary")
      ),
      card_body(
        DTOutput("data_table")
      )
    )
  ),

  # About Panel
  nav_panel(
    title = "About",
    icon = bsicons::bs_icon("info-circle"),
    layout_column_wrap(
      width = 1/2,
      card(
        card_header("About This Dashboard"),
        card_body(
          h4("Sales Analytics Dashboard"),
          p("This dashboard demonstrates proficiency in building enterprise-grade
            Shiny applications with modern best practices."),
          h5("Features"),
          tags$ul(
            tags$li("Interactive date range filtering with comparison periods"),
            tags$li("KPI cards with period-over-period comparisons"),
            tags$li("Dynamic visualizations using plotly"),
            tags$li("Modular architecture for maintainability"),
            tags$li("Responsive design with bslib"),
            tags$li("Data export functionality")
          )
        )
      ),
      card(
        card_header("Technical Stack"),
        card_body(
          h5("Technologies Used"),
          tags$ul(
            tags$li(tags$strong("Shiny"), " - Reactive web framework"),
            tags$li(tags$strong("bslib"), " - Bootstrap 5 theming"),
            tags$li(tags$strong("plotly"), " - Interactive visualizations"),
            tags$li(tags$strong("DT"), " - Interactive data tables"),
            tags$li(tags$strong("dplyr"), " - Data manipulation")
          ),
          h5("Architecture Patterns"),
          tags$ul(
            tags$li("Shiny modules for component isolation"),
            tags$li("Reactive expressions for efficient computation"),
            tags$li("Separation of concerns (UI, server, data)")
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

  # Filtered data reactive
  filtered_data <- reactive({
    data <- sales_data

    # Date filter
    data <- data %>%
      filter(
        order_date >= input$date_range[1],
        order_date <= input$date_range[2]
      )

    # Region filter
    if (!is.null(input$region) && input$region != "") {
      data <- data %>% filter(region == input$region)
    }

    # Category filter
    if (!is.null(input$category) && input$category != "") {
      data <- data %>% filter(category == input$category)
    }

    # Channel filter
    if (!is.null(input$channel) && input$channel != "") {
      data <- data %>% filter(channel == input$channel)
    }

    data
  })

  # Previous period data (for comparison)
  previous_period_data <- reactive({
    current_start <- input$date_range[1]
    current_end <- input$date_range[2]
    period_length <- as.numeric(current_end - current_start)

    prev_start <- current_start - period_length - 1
    prev_end <- current_start - 1

    data <- sales_data %>%
      filter(
        order_date >= prev_start,
        order_date <= prev_end
      )

    # Apply same filters
    if (!is.null(input$region) && input$region != "") {
      data <- data %>% filter(region == input$region)
    }
    if (!is.null(input$category) && input$category != "") {
      data <- data %>% filter(category == input$category)
    }
    if (!is.null(input$channel) && input$channel != "") {
      data <- data %>% filter(channel == input$channel)
    }

    data
  })

  # Initialize modules
  kpi_cards_server("kpi", filtered_data, previous_period_data)
  revenue_trend_server("revenue_trend", filtered_data)
  category_chart_server("category", filtered_data)
  regional_chart_server("regional", filtered_data)
  top_products_server("top_products", filtered_data)
  channel_chart_server("channel", filtered_data)

  # Data table
  output$data_table <- renderDT({
    datatable(
      filtered_data() %>%
        select(
          `Order ID` = order_id,
          `Date` = order_date,
          `Product` = product_name,
          `Category` = category,
          `Region` = region,
          `Channel` = channel,
          `Qty` = quantity,
          `Unit Price` = unit_price,
          `Total` = total
        ),
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        dom = 'Bfrtip',
        columnDefs = list(
          list(className = 'dt-right', targets = c(6, 7, 8))
        )
      ),
      rownames = FALSE,
      class = "display compact"
    ) %>%
      formatCurrency(columns = c("Unit Price", "Total"), digits = 2) %>%
      formatRound(columns = "Qty", digits = 0)
  })

  # Download handler
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("sales_data_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
