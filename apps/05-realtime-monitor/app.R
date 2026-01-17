# Real-time Simulation Dashboard
# Live monitoring dashboard with simulated data
#
# Skills demonstrated:
# - invalidateLater for real-time updates
# - reactiveVal for state management
# - Time series visualization
# - Performance optimization
# - Custom gauges and indicators

library(shiny)
library(bslib)
library(bsicons)
library(plotly)
library(dplyr)

# Source simulator
source("R/data_simulator.R")

# Constants
MAX_HISTORY <- 100  # Maximum data points to keep
UPDATE_INTERVAL <- 1000  # Update every 1 second

# Alert thresholds
THRESHOLDS <- list(
  cpu = list(warning = 70, critical = 90),
  memory = list(warning = 80, critical = 95),
  latency = list(warning = 100, critical = 200),
  error_rate = list(warning = 5, critical = 10)
)

# Colors
COLORS <- list(
  normal = "#18BC9C",
  warning = "#F39C12",
  critical = "#E74C3C",
  primary = "#2C3E50"
)

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "Real-time Monitor",
  id = "nav",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#E74C3C",
    secondary = "#2C3E50",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  header = tags$style(HTML("
    .metric-card {
      text-align: center;
      transition: all 0.3s ease;
    }
    .metric-value {
      font-size: 2.5rem;
      font-weight: bold;
      line-height: 1.2;
    }
    .metric-label {
      font-size: 0.875rem;
      color: #6c757d;
    }
    .status-indicator {
      width: 12px;
      height: 12px;
      border-radius: 50%;
      display: inline-block;
      margin-right: 8px;
    }
    .status-ok { background-color: #18BC9C; }
    .status-warning { background-color: #F39C12; }
    .status-critical { background-color: #E74C3C; animation: pulse 1s infinite; }
    @keyframes pulse {
      0% { opacity: 1; }
      50% { opacity: 0.5; }
      100% { opacity: 1; }
    }
    .gauge-container {
      position: relative;
      width: 100%;
      height: 120px;
    }
  ")),

  # Server Metrics Panel
  nav_panel(
    title = "Server Metrics",
    icon = bsicons::bs_icon("hdd-stack"),

    # Control bar
    card(
      card_body(
        class = "py-2",
        layout_columns(
          col_widths = c(2, 2, 4, 4),
          actionButton("toggle_monitoring", "Start Monitoring",
                      class = "btn-success w-100", icon = icon("play")),
          actionButton("reset_data", "Reset Data",
                      class = "btn-outline-secondary w-100", icon = icon("refresh")),
          div(
            class = "d-flex align-items-center",
            span("Update interval: "),
            sliderInput("update_interval", NULL, min = 500, max = 5000,
                       value = 1000, step = 500, post = "ms", width = "200px")
          ),
          div(
            class = "d-flex align-items-center justify-content-end",
            span(class = "me-2", "Status:"),
            uiOutput("monitoring_status")
          )
        )
      )
    ),

    # KPI Cards
    layout_column_wrap(
      width = 1/4,
      fill = FALSE,

      # CPU Card
      card(
        class = "metric-card",
        card_body(
          uiOutput("cpu_indicator"),
          div(class = "metric-value", textOutput("cpu_value", inline = TRUE), "%"),
          div(class = "metric-label", "CPU Usage")
        )
      ),

      # Memory Card
      card(
        class = "metric-card",
        card_body(
          uiOutput("memory_indicator"),
          div(class = "metric-value", textOutput("memory_value", inline = TRUE), "%"),
          div(class = "metric-label", "Memory Usage")
        )
      ),

      # Latency Card
      card(
        class = "metric-card",
        card_body(
          uiOutput("latency_indicator"),
          div(class = "metric-value", textOutput("latency_value", inline = TRUE), "ms"),
          div(class = "metric-label", "Avg Latency")
        )
      ),

      # Requests Card
      card(
        class = "metric-card",
        card_body(
          div(style = paste0("color: ", COLORS$primary, ";"),
              bsicons::bs_icon("graph-up", size = "2rem")),
          div(class = "metric-value", textOutput("requests_value", inline = TRUE)),
          div(class = "metric-label", "Requests/sec")
        )
      )
    ),

    # Charts row 1
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("CPU & Memory Over Time"),
        card_body(
          plotlyOutput("cpu_memory_chart", height = "250px")
        )
      ),
      card(
        card_header("Network Traffic (MB/s)"),
        card_body(
          plotlyOutput("network_chart", height = "250px")
        )
      )
    ),

    # Charts row 2
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Request & Error Rate"),
        card_body(
          plotlyOutput("requests_chart", height = "250px")
        )
      ),
      card(
        card_header("Response Latency"),
        card_body(
          plotlyOutput("latency_chart", height = "250px")
        )
      )
    )
  ),

  # System Health Panel
  nav_panel(
    title = "System Health",
    icon = bsicons::bs_icon("heart-pulse"),

    layout_columns(
      col_widths = c(4, 8),

      # Alerts panel
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Active Alerts"),
          uiOutput("alert_count_badge")
        ),
        card_body(
          style = "max-height: 400px; overflow-y: auto;",
          uiOutput("alerts_list")
        )
      ),

      # Gauges
      card(
        card_header("Resource Utilization"),
        card_body(
          layout_column_wrap(
            width = 1/2,
            div(
              tags$h6(class = "text-center", "CPU"),
              plotlyOutput("cpu_gauge", height = "180px")
            ),
            div(
              tags$h6(class = "text-center", "Memory"),
              plotlyOutput("memory_gauge", height = "180px")
            ),
            div(
              tags$h6(class = "text-center", "Disk I/O"),
              plotlyOutput("disk_gauge", height = "180px")
            ),
            div(
              tags$h6(class = "text-center", "Network"),
              plotlyOutput("network_gauge", height = "180px")
            )
          )
        )
      )
    ),

    # Historical summary
    card(
      card_header("Performance Summary (Last 100 samples)"),
      card_body(
        layout_column_wrap(
          width = 1/4,
          value_box(
            title = "Avg CPU",
            value = textOutput("avg_cpu", inline = TRUE),
            theme = "secondary"
          ),
          value_box(
            title = "Max Memory",
            value = textOutput("max_memory", inline = TRUE),
            theme = "secondary"
          ),
          value_box(
            title = "Total Requests",
            value = textOutput("total_requests", inline = TRUE),
            theme = "secondary"
          ),
          value_box(
            title = "Error Rate",
            value = textOutput("error_rate", inline = TRUE),
            theme = "secondary"
          )
        )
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
        card_header("About This App"),
        card_body(
          h4("Real-time Simulation Dashboard"),
          p("A server monitoring dashboard demonstrating real-time data
            visualization and reactive programming patterns."),
          h5("Features"),
          tags$ul(
            tags$li("Live-updating metrics with configurable refresh rate"),
            tags$li("Interactive time series charts"),
            tags$li("Threshold-based alerts"),
            tags$li("Gauge visualizations"),
            tags$li("Historical data tracking")
          )
        )
      ),
      card(
        card_header("Technical Stack"),
        card_body(
          h5("Real-time Patterns"),
          tags$ul(
            tags$li(tags$strong("invalidateLater()"), " - Periodic refresh"),
            tags$li(tags$strong("reactiveVal()"), " - State management"),
            tags$li(tags$strong("isolate()"), " - Prevent cascading updates"),
            tags$li(tags$strong("throttle/debounce"), " - Performance optimization")
          ),
          h5("Visualization"),
          tags$ul(
            tags$li("Plotly time series with rolling window"),
            tags$li("Gauge charts with threshold indicators"),
            tags$li("Dynamic alert system")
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

  # State management
  is_running <- reactiveVal(FALSE)
  current_data <- reactiveVal(NULL)
  history <- reactiveVal(list())
  alerts <- reactiveVal(list())

  # Toggle monitoring
  observeEvent(input$toggle_monitoring, {
    is_running(!is_running())

    if (is_running()) {
      updateActionButton(session, "toggle_monitoring",
                        label = "Stop Monitoring", icon = icon("stop"))
      session$sendCustomMessage("updateButtonClass",
                               list(id = "toggle_monitoring", class = "btn-danger"))
    } else {
      updateActionButton(session, "toggle_monitoring",
                        label = "Start Monitoring", icon = icon("play"))
    }
  })

  # Reset data
  observeEvent(input$reset_data, {
    current_data(NULL)
    history(list())
    alerts(list())
  })

  # Real-time data generation
  observe({
    if (is_running()) {
      invalidateLater(input$update_interval)

      # Generate new data point
      prev <- isolate(current_data())
      new_data <- simulate_server_metrics(prev)
      current_data(new_data)

      # Update history
      hist <- isolate(history())
      hist <- c(hist, list(new_data))
      if (length(hist) > MAX_HISTORY) {
        hist <- hist[(length(hist) - MAX_HISTORY + 1):length(hist)]
      }
      history(hist)

      # Check alerts
      check_alerts(new_data)
    }
  })

  # Alert checking function
  check_alerts <- function(data) {
    current_alerts <- list()

    # CPU alert
    if (data$cpu >= THRESHOLDS$cpu$critical) {
      current_alerts <- c(current_alerts, list(list(
        type = "critical",
        metric = "CPU",
        message = paste0("CPU usage critical: ", data$cpu, "%"),
        time = format(Sys.time(), "%H:%M:%S")
      )))
    } else if (data$cpu >= THRESHOLDS$cpu$warning) {
      current_alerts <- c(current_alerts, list(list(
        type = "warning",
        metric = "CPU",
        message = paste0("CPU usage high: ", data$cpu, "%"),
        time = format(Sys.time(), "%H:%M:%S")
      )))
    }

    # Memory alert
    if (data$memory >= THRESHOLDS$memory$critical) {
      current_alerts <- c(current_alerts, list(list(
        type = "critical",
        metric = "Memory",
        message = paste0("Memory usage critical: ", data$memory, "%"),
        time = format(Sys.time(), "%H:%M:%S")
      )))
    } else if (data$memory >= THRESHOLDS$memory$warning) {
      current_alerts <- c(current_alerts, list(list(
        type = "warning",
        metric = "Memory",
        message = paste0("Memory usage high: ", data$memory, "%"),
        time = format(Sys.time(), "%H:%M:%S")
      )))
    }

    # Latency alert
    if (data$latency >= THRESHOLDS$latency$critical) {
      current_alerts <- c(current_alerts, list(list(
        type = "critical",
        metric = "Latency",
        message = paste0("Latency critical: ", data$latency, "ms"),
        time = format(Sys.time(), "%H:%M:%S")
      )))
    }

    if (length(current_alerts) > 0) {
      all_alerts <- c(current_alerts, isolate(alerts()))
      if (length(all_alerts) > 20) {
        all_alerts <- all_alerts[1:20]
      }
      alerts(all_alerts)
    }
  }

  # Monitoring status indicator
  output$monitoring_status <- renderUI({
    if (is_running()) {
      span(
        span(class = "status-indicator status-ok"),
        "Running"
      )
    } else {
      span(
        span(class = "status-indicator", style = "background-color: #6c757d;"),
        "Stopped"
      )
    }
  })

  # Helper function for status color
  get_status_class <- function(value, thresholds) {
    if (value >= thresholds$critical) "status-critical"
    else if (value >= thresholds$warning) "status-warning"
    else "status-ok"
  }

  get_status_color <- function(value, thresholds) {
    if (value >= thresholds$critical) COLORS$critical
    else if (value >= thresholds$warning) COLORS$warning
    else COLORS$normal
  }

  # Metric indicators
  output$cpu_indicator <- renderUI({
    data <- current_data()
    if (is.null(data)) return(span(class = "status-indicator", style = "background-color: #6c757d;"))
    span(class = paste("status-indicator", get_status_class(data$cpu, THRESHOLDS$cpu)))
  })

  output$memory_indicator <- renderUI({
    data <- current_data()
    if (is.null(data)) return(span(class = "status-indicator", style = "background-color: #6c757d;"))
    span(class = paste("status-indicator", get_status_class(data$memory, THRESHOLDS$memory)))
  })

  output$latency_indicator <- renderUI({
    data <- current_data()
    if (is.null(data)) return(span(class = "status-indicator", style = "background-color: #6c757d;"))
    span(class = paste("status-indicator", get_status_class(data$latency, THRESHOLDS$latency)))
  })

  # Metric values
  output$cpu_value <- renderText({
    data <- current_data()
    if (is.null(data)) "0" else data$cpu
  })

  output$memory_value <- renderText({
    data <- current_data()
    if (is.null(data)) "0" else data$memory
  })

  output$latency_value <- renderText({
    data <- current_data()
    if (is.null(data)) "0" else data$latency
  })

  output$requests_value <- renderText({
    data <- current_data()
    if (is.null(data)) "0" else data$requests
  })

  # CPU & Memory chart
  output$cpu_memory_chart <- renderPlotly({
    hist <- history()

    if (length(hist) < 2) {
      return(plot_ly() %>%
        layout(
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          annotations = list(
            list(text = "Waiting for data...", showarrow = FALSE, font = list(size = 14))
          )
        ))
    }

    df <- data.frame(
      time = sapply(hist, function(x) format(x$timestamp, "%H:%M:%S")),
      cpu = sapply(hist, function(x) x$cpu),
      memory = sapply(hist, function(x) x$memory),
      stringsAsFactors = FALSE
    )

    plot_ly(df) %>%
      add_lines(x = ~time, y = ~cpu, name = "CPU",
               line = list(color = COLORS$critical, width = 2)) %>%
      add_lines(x = ~time, y = ~memory, name = "Memory",
               line = list(color = COLORS$primary, width = 2)) %>%
      layout(
        xaxis = list(title = "", tickangle = -45, showgrid = FALSE),
        yaxis = list(title = "%", range = c(0, 100), gridcolor = "#f0f0f0"),
        legend = list(orientation = "h", y = 1.1),
        margin = list(l = 40, r = 20, t = 20, b = 60),
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Network chart
  output$network_chart <- renderPlotly({
    hist <- history()

    if (length(hist) < 2) {
      return(plot_ly() %>%
        layout(
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          annotations = list(
            list(text = "Waiting for data...", showarrow = FALSE, font = list(size = 14))
          )
        ))
    }

    df <- data.frame(
      time = sapply(hist, function(x) format(x$timestamp, "%H:%M:%S")),
      inbound = sapply(hist, function(x) x$network_in / 1000),
      outbound = sapply(hist, function(x) x$network_out / 1000),
      stringsAsFactors = FALSE
    )

    plot_ly(df) %>%
      add_lines(x = ~time, y = ~inbound, name = "Inbound",
               line = list(color = COLORS$normal, width = 2),
               fill = "tozeroy", fillcolor = paste0(COLORS$normal, "40")) %>%
      add_lines(x = ~time, y = ~outbound, name = "Outbound",
               line = list(color = COLORS$warning, width = 2)) %>%
      layout(
        xaxis = list(title = "", tickangle = -45, showgrid = FALSE),
        yaxis = list(title = "MB/s", gridcolor = "#f0f0f0"),
        legend = list(orientation = "h", y = 1.1),
        margin = list(l = 40, r = 20, t = 20, b = 60),
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Requests chart
  output$requests_chart <- renderPlotly({
    hist <- history()

    if (length(hist) < 2) {
      return(plot_ly() %>%
        layout(
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          annotations = list(
            list(text = "Waiting for data...", showarrow = FALSE, font = list(size = 14))
          )
        ))
    }

    df <- data.frame(
      time = sapply(hist, function(x) format(x$timestamp, "%H:%M:%S")),
      requests = sapply(hist, function(x) x$requests),
      errors = sapply(hist, function(x) x$errors),
      stringsAsFactors = FALSE
    )

    plot_ly(df) %>%
      add_bars(x = ~time, y = ~requests, name = "Requests",
              marker = list(color = COLORS$primary)) %>%
      add_bars(x = ~time, y = ~errors, name = "Errors",
              marker = list(color = COLORS$critical)) %>%
      layout(
        barmode = "overlay",
        xaxis = list(title = "", tickangle = -45, showgrid = FALSE),
        yaxis = list(title = "Count", gridcolor = "#f0f0f0"),
        legend = list(orientation = "h", y = 1.1),
        margin = list(l = 40, r = 20, t = 20, b = 60),
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Latency chart
  output$latency_chart <- renderPlotly({
    hist <- history()

    if (length(hist) < 2) {
      return(plot_ly() %>%
        layout(
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          annotations = list(
            list(text = "Waiting for data...", showarrow = FALSE, font = list(size = 14))
          )
        ))
    }

    df <- data.frame(
      time = sapply(hist, function(x) format(x$timestamp, "%H:%M:%S")),
      latency = sapply(hist, function(x) x$latency),
      stringsAsFactors = FALSE
    )

    plot_ly(df) %>%
      add_lines(x = ~time, y = ~latency, name = "Latency",
               line = list(color = COLORS$warning, width = 2),
               fill = "tozeroy", fillcolor = paste0(COLORS$warning, "30")) %>%
      add_lines(x = ~time, y = rep(THRESHOLDS$latency$warning, nrow(df)),
               name = "Warning", line = list(color = COLORS$warning, dash = "dash", width = 1)) %>%
      add_lines(x = ~time, y = rep(THRESHOLDS$latency$critical, nrow(df)),
               name = "Critical", line = list(color = COLORS$critical, dash = "dash", width = 1)) %>%
      layout(
        xaxis = list(title = "", tickangle = -45, showgrid = FALSE),
        yaxis = list(title = "ms", gridcolor = "#f0f0f0"),
        legend = list(orientation = "h", y = 1.1),
        margin = list(l = 40, r = 20, t = 20, b = 60),
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Gauge helper
  create_gauge <- function(value, max_val, thresholds) {
    color <- get_status_color(value, thresholds)

    plot_ly(
      type = "indicator",
      mode = "gauge+number",
      value = value,
      gauge = list(
        axis = list(range = list(0, max_val)),
        bar = list(color = color),
        steps = list(
          list(range = c(0, thresholds$warning), color = "#e8f5e9"),
          list(range = c(thresholds$warning, thresholds$critical), color = "#fff3e0"),
          list(range = c(thresholds$critical, max_val), color = "#ffebee")
        ),
        threshold = list(
          line = list(color = "red", width = 2),
          value = thresholds$critical
        )
      )
    ) %>%
      layout(
        margin = list(l = 20, r = 20, t = 40, b = 20),
        paper_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  }

  output$cpu_gauge <- renderPlotly({
    data <- current_data()
    val <- if (is.null(data)) 0 else data$cpu
    create_gauge(val, 100, THRESHOLDS$cpu)
  })

  output$memory_gauge <- renderPlotly({
    data <- current_data()
    val <- if (is.null(data)) 0 else data$memory
    create_gauge(val, 100, THRESHOLDS$memory)
  })

  output$disk_gauge <- renderPlotly({
    data <- current_data()
    val <- if (is.null(data)) 0 else (data$disk_read + data$disk_write) / 2
    create_gauge(val, 200, list(warning = 100, critical = 150))
  })

  output$network_gauge <- renderPlotly({
    data <- current_data()
    val <- if (is.null(data)) 0 else (data$network_in + data$network_out) / 20
    create_gauge(val, 200, list(warning = 100, critical = 150))
  })

  # Alerts
  output$alert_count_badge <- renderUI({
    n <- length(alerts())
    if (n == 0) return(span(class = "badge bg-success", "0"))
    critical_count <- sum(sapply(alerts(), function(a) a$type == "critical"))
    if (critical_count > 0) {
      span(class = "badge bg-danger", n)
    } else {
      span(class = "badge bg-warning", n)
    }
  })

  output$alerts_list <- renderUI({
    alert_list <- alerts()

    if (length(alert_list) == 0) {
      return(div(class = "text-center text-muted py-4",
                bsicons::bs_icon("check-circle", size = "2rem"),
                tags$p("No active alerts")))
    }

    alert_cards <- lapply(alert_list, function(alert) {
      div(
        class = paste0("alert alert-", if (alert$type == "critical") "danger" else "warning", " py-2 mb-2"),
        div(class = "d-flex justify-content-between"),
        tags$small(class = "fw-bold", alert$metric),
        tags$small(class = "text-muted", alert$time),
        div(alert$message)
      )
    })

    do.call(tagList, alert_cards)
  })

  # Summary statistics
  output$avg_cpu <- renderText({
    hist <- history()
    if (length(hist) == 0) return("0%")
    avg <- mean(sapply(hist, function(x) x$cpu))
    paste0(round(avg, 1), "%")
  })

  output$max_memory <- renderText({
    hist <- history()
    if (length(hist) == 0) return("0%")
    max_mem <- max(sapply(hist, function(x) x$memory))
    paste0(round(max_mem, 1), "%")
  })

  output$total_requests <- renderText({
    hist <- history()
    if (length(hist) == 0) return("0")
    total <- sum(sapply(hist, function(x) x$requests))
    format(total, big.mark = ",")
  })

  output$error_rate <- renderText({
    hist <- history()
    if (length(hist) == 0) return("0%")
    total_req <- sum(sapply(hist, function(x) x$requests))
    total_err <- sum(sapply(hist, function(x) x$errors))
    if (total_req == 0) return("0%")
    paste0(round(total_err / total_req * 100, 2), "%")
  })
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
