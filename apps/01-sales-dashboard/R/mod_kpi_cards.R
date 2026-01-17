# KPI Cards Module
# Displays key performance indicators in value boxes

# Module UI
kpi_cards_ui <- function(id) {
  ns <- NS(id)

  layout_column_wrap(
    width = 1/4,
    fill = FALSE,
    value_box(
      title = "Total Revenue",
      value = textOutput(ns("revenue"), inline = TRUE),
      showcase = bsicons::bs_icon("currency-dollar"),
      theme = "primary",
      p(textOutput(ns("revenue_change"), inline = TRUE), " vs previous period")
    ),
    value_box(
      title = "Total Orders",
      value = textOutput(ns("orders"), inline = TRUE),
      showcase = bsicons::bs_icon("cart-check"),
      theme = "success",
      p(textOutput(ns("orders_change"), inline = TRUE), " vs previous period")
    ),
    value_box(
      title = "Avg Order Value",
      value = textOutput(ns("aov"), inline = TRUE),
      showcase = bsicons::bs_icon("graph-up"),
      theme = "info",
      p(textOutput(ns("aov_change"), inline = TRUE), " vs previous period")
    ),
    value_box(
      title = "Units Sold",
      value = textOutput(ns("units"), inline = TRUE),
      showcase = bsicons::bs_icon("box-seam"),
      theme = "warning",
      p(textOutput(ns("units_change"), inline = TRUE), " vs previous period")
    )
  )
}

# Module Server
kpi_cards_server <- function(id, current_data, previous_data) {
  moduleServer(id, function(input, output, session) {

    # Helper function to format currency
    format_currency <- function(x) {
      if (is.na(x) || !is.numeric(x)) return("$0")
      if (x >= 1e6) {
        paste0("$", round(x / 1e6, 1), "M")
      } else if (x >= 1e3) {
        paste0("$", round(x / 1e3, 1), "K")
      } else {
        paste0("$", round(x, 0))
      }
    }

    # Helper function to format numbers
    format_number <- function(x) {
      if (is.na(x) || !is.numeric(x)) return("0")
      if (x >= 1e6) {
        paste0(round(x / 1e6, 1), "M")
      } else if (x >= 1e3) {
        paste0(round(x / 1e3, 1), "K")
      } else {
        format(round(x, 0), big.mark = ",")
      }
    }

    # Helper function to format change percentage
    format_change <- function(current, previous) {
      if (is.na(previous) || previous == 0) return("N/A")
      change <- (current - previous) / previous * 100
      if (change >= 0) {
        paste0("\u25B2 ", round(change, 1), "%")
      } else {
        paste0("\u25BC ", abs(round(change, 1)), "%")
      }
    }

    # Current period metrics
    current_metrics <- reactive({
      req(current_data())
      data <- current_data()
      list(
        revenue = sum(data$total, na.rm = TRUE),
        orders = nrow(data),
        aov = mean(data$total, na.rm = TRUE),
        units = sum(data$quantity, na.rm = TRUE)
      )
    })

    # Previous period metrics
    previous_metrics <- reactive({
      data <- previous_data()
      if (is.null(data) || nrow(data) == 0) {
        return(list(revenue = NA, orders = NA, aov = NA, units = NA))
      }
      list(
        revenue = sum(data$total, na.rm = TRUE),
        orders = nrow(data),
        aov = mean(data$total, na.rm = TRUE),
        units = sum(data$quantity, na.rm = TRUE)
      )
    })

    # Revenue outputs
    output$revenue <- renderText({
      format_currency(current_metrics()$revenue)
    })
    output$revenue_change <- renderText({
      format_change(current_metrics()$revenue, previous_metrics()$revenue)
    })

    # Orders outputs
    output$orders <- renderText({
      format_number(current_metrics()$orders)
    })
    output$orders_change <- renderText({
      format_change(current_metrics()$orders, previous_metrics()$orders)
    })

    # AOV outputs
    output$aov <- renderText({
      format_currency(current_metrics()$aov)
    })
    output$aov_change <- renderText({
      format_change(current_metrics()$aov, previous_metrics()$aov)
    })

    # Units outputs
    output$units <- renderText({
      format_number(current_metrics()$units)
    })
    output$units_change <- renderText({
      format_change(current_metrics()$units, previous_metrics()$units)
    })
  })
}
