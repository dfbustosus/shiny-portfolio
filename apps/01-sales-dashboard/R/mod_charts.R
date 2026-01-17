# Charts Module
# Contains all visualization components for the sales dashboard

library(plotly)
library(dplyr)

# Color palette
CHART_COLORS <- c("#2C3E50", "#18BC9C", "#3498DB", "#F39C12", "#E74C3C", "#9B59B6", "#1ABC9C", "#34495E")

# ============================================================================
# Revenue Trend Chart Module
# ============================================================================

revenue_trend_ui <- function(id) {
  ns <- NS(id)
  card(
    card_header(
      class = "d-flex justify-content-between align-items-center",
      span("Revenue Trend"),
      selectInput(
        ns("aggregation"),
        label = NULL,
        choices = c("Daily" = "day", "Weekly" = "week", "Monthly" = "month"),
        selected = "day",
        width = "120px"
      )
    ),
    card_body(
      plotlyOutput(ns("plot"), height = "300px")
    )
  )
}

revenue_trend_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    aggregated_data <- reactive({
      req(data())
      df <- data()

      if (input$aggregation == "day") {
        df %>%
          group_by(date = order_date) %>%
          summarise(revenue = sum(total, na.rm = TRUE), .groups = "drop") %>%
          arrange(date)
      } else if (input$aggregation == "week") {
        df %>%
          mutate(date = as.Date(cut(order_date, "week"))) %>%
          group_by(date) %>%
          summarise(revenue = sum(total, na.rm = TRUE), .groups = "drop") %>%
          arrange(date)
      } else {
        df %>%
          mutate(date = as.Date(paste0(format(order_date, "%Y-%m"), "-01"))) %>%
          group_by(date) %>%
          summarise(revenue = sum(total, na.rm = TRUE), .groups = "drop") %>%
          arrange(date)
      }
    })

    output$plot <- renderPlotly({
      df <- aggregated_data()

      plot_ly(df, x = ~date, y = ~revenue, type = "scatter", mode = "lines+markers",
              line = list(color = CHART_COLORS[1], width = 2),
              marker = list(color = CHART_COLORS[1], size = 6),
              hovertemplate = paste(
                "<b>Date:</b> %{x}<br>",
                "<b>Revenue:</b> $%{y:,.0f}<extra></extra>"
              )) %>%
        layout(
          xaxis = list(title = "", gridcolor = "#f0f0f0"),
          yaxis = list(title = "Revenue ($)", gridcolor = "#f0f0f0", tickformat = "$,.0f"),
          hovermode = "x unified",
          margin = list(l = 60, r = 20, t = 20, b = 40),
          plot_bgcolor = "white",
          paper_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    })
  })
}

# ============================================================================
# Category Performance Module
# ============================================================================

category_chart_ui <- function(id) {
  ns <- NS(id)
  card(
    card_header("Revenue by Category"),
    card_body(
      plotlyOutput(ns("plot"), height = "300px")
    )
  )
}

category_chart_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    output$plot <- renderPlotly({
      req(data())

      df <- data() %>%
        group_by(category) %>%
        summarise(revenue = sum(total, na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(revenue))

      plot_ly(df, x = ~reorder(category, revenue), y = ~revenue, type = "bar",
              marker = list(color = CHART_COLORS[2]),
              hovertemplate = paste(
                "<b>%{x}</b><br>",
                "Revenue: $%{y:,.0f}<extra></extra>"
              )) %>%
        layout(
          xaxis = list(title = "", tickangle = -45),
          yaxis = list(title = "Revenue ($)", tickformat = "$,.0f", gridcolor = "#f0f0f0"),
          margin = list(l = 60, r = 20, t = 20, b = 80),
          plot_bgcolor = "white",
          paper_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    })
  })
}

# ============================================================================
# Regional Distribution Module
# ============================================================================

regional_chart_ui <- function(id) {
  ns <- NS(id)
  card(
    card_header("Regional Distribution"),
    card_body(
      plotlyOutput(ns("plot"), height = "300px")
    )
  )
}

regional_chart_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    output$plot <- renderPlotly({
      req(data())

      df <- data() %>%
        group_by(region) %>%
        summarise(
          revenue = sum(total, na.rm = TRUE),
          orders = n(),
          .groups = "drop"
        ) %>%
        mutate(pct = revenue / sum(revenue) * 100)

      plot_ly(df, labels = ~region, values = ~revenue, type = "pie",
              hole = 0.5,
              marker = list(colors = CHART_COLORS[1:nrow(df)]),
              textinfo = "label+percent",
              textposition = "outside",
              hovertemplate = paste(
                "<b>%{label}</b><br>",
                "Revenue: $%{value:,.0f}<br>",
                "Share: %{percent}<extra></extra>"
              )) %>%
        layout(
          showlegend = FALSE,
          margin = list(l = 20, r = 20, t = 20, b = 20)
        ) %>%
        config(displayModeBar = FALSE)
    })
  })
}

# ============================================================================
# Top Products Module
# ============================================================================

top_products_ui <- function(id) {
  ns <- NS(id)
  card(
    card_header(
      class = "d-flex justify-content-between align-items-center",
      span("Top Products"),
      selectInput(
        ns("metric"),
        label = NULL,
        choices = c("By Revenue" = "revenue", "By Units" = "units"),
        selected = "revenue",
        width = "120px"
      )
    ),
    card_body(
      plotlyOutput(ns("plot"), height = "300px")
    )
  )
}

top_products_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    output$plot <- renderPlotly({
      req(data())

      df <- data() %>%
        group_by(product_name) %>%
        summarise(
          revenue = sum(total, na.rm = TRUE),
          units = sum(quantity, na.rm = TRUE),
          .groups = "drop"
        )

      if (input$metric == "revenue") {
        df <- df %>% arrange(desc(revenue)) %>% head(10)
        y_val <- df$revenue
        y_title <- "Revenue ($)"
        y_format <- "$,.0f"
        hover_template <- "<b>%{y}</b><br>Revenue: $%{x:,.0f}<extra></extra>"
      } else {
        df <- df %>% arrange(desc(units)) %>% head(10)
        y_val <- df$units
        y_title <- "Units Sold"
        y_format <- ",.0f"
        hover_template <- "<b>%{y}</b><br>Units: %{x:,.0f}<extra></extra>"
      }

      plot_ly(df, y = ~reorder(product_name, y_val), x = ~y_val, type = "bar",
              orientation = "h",
              marker = list(color = CHART_COLORS[3]),
              hovertemplate = hover_template) %>%
        layout(
          xaxis = list(title = y_title, tickformat = y_format, gridcolor = "#f0f0f0"),
          yaxis = list(title = ""),
          margin = list(l = 120, r = 20, t = 20, b = 40),
          plot_bgcolor = "white",
          paper_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    })
  })
}

# ============================================================================
# Channel Performance Module
# ============================================================================

channel_chart_ui <- function(id) {
  ns <- NS(id)
  card(
    card_header("Sales by Channel"),
    card_body(
      plotlyOutput(ns("plot"), height = "300px")
    )
  )
}

channel_chart_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    output$plot <- renderPlotly({
      req(data())

      df <- data() %>%
        group_by(channel) %>%
        summarise(
          revenue = sum(total, na.rm = TRUE),
          orders = n(),
          avg_order = mean(total, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(desc(revenue))

      plot_ly(df) %>%
        add_bars(x = ~channel, y = ~revenue, name = "Revenue",
                 marker = list(color = CHART_COLORS[1]),
                 hovertemplate = "<b>%{x}</b><br>Revenue: $%{y:,.0f}<extra></extra>") %>%
        layout(
          xaxis = list(title = ""),
          yaxis = list(title = "Revenue ($)", tickformat = "$,.0f", gridcolor = "#f0f0f0"),
          margin = list(l = 60, r = 20, t = 20, b = 40),
          plot_bgcolor = "white",
          paper_bgcolor = "white",
          showlegend = FALSE
        ) %>%
        config(displayModeBar = FALSE)
    })
  })
}
