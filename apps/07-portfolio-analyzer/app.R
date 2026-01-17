# Portfolio Risk Analyzer
# Financial analytics demonstrating risk metrics and Monte Carlo simulation
#
# Skills demonstrated:
# - Financial domain expertise
# - Monte Carlo simulation
# - Risk metrics (VaR, CVaR, Sharpe, Drawdown)
# - Correlation analysis
# - Interactive portfolio construction

library(shiny)
library(bslib)
library(bsicons)
library(plotly)
library(dplyr)
library(tidyr)
library(DT)

# Source utilities
source("R/finance_utils.R")

# Generate data
SYMBOLS <- c("TECH", "BANK", "HEALTH", "ENERGY", "RETAIL")
stock_data <- generate_stock_data(SYMBOLS)
returns_wide <- calculate_returns(stock_data)
returns_matrix <- as.matrix(returns_wide[, -1])

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "Portfolio Risk Analyzer",
  id = "nav",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#1B4965",
    secondary = "#5FA8D3",
    success = "#18BC9C",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  header = tags$style(HTML("
    .weight-slider .irs { width: 100%; }
    .risk-metric { font-size: 1.5rem; font-weight: bold; }
    .metric-label { font-size: 0.875rem; color: #6c757d; }
  ")),

  # Portfolio Construction Panel
  nav_panel(
    title = "Portfolio Builder",
    icon = bsicons::bs_icon("pie-chart"),

    layout_sidebar(
      sidebar = sidebar(
        width = 350,
        title = "Portfolio Weights",

        # Weight sliders
        lapply(SYMBOLS, function(sym) {
          sliderInput(
            paste0("weight_", sym),
            paste0(sym, " Weight"),
            min = 0, max = 100, value = 20, step = 1, post = "%"
          )
        }),

        hr(),

        # Rebalance buttons
        actionButton("equal_weight", "Equal Weight", class = "btn-outline-primary btn-sm w-100 mb-2"),
        actionButton("optimize_sharpe", "Optimize Sharpe", class = "btn-outline-success btn-sm w-100"),

        hr(),

        # Weight summary
        verbatimTextOutput("weight_summary")
      ),

      # Main content
      layout_column_wrap(
        width = 1,

        # Risk Metrics Cards
        layout_column_wrap(
          width = 1/5,
          fill = FALSE,
          value_box(
            title = "Annual Return",
            value = textOutput("annual_return", inline = TRUE),
            showcase = bsicons::bs_icon("graph-up-arrow"),
            theme = "success"
          ),
          value_box(
            title = "Volatility",
            value = textOutput("volatility", inline = TRUE),
            showcase = bsicons::bs_icon("activity"),
            theme = "warning"
          ),
          value_box(
            title = "Sharpe Ratio",
            value = textOutput("sharpe", inline = TRUE),
            showcase = bsicons::bs_icon("lightning"),
            theme = "primary"
          ),
          value_box(
            title = "VaR (95%)",
            value = textOutput("var_95", inline = TRUE),
            showcase = bsicons::bs_icon("shield-exclamation"),
            theme = "danger"
          ),
          value_box(
            title = "Max Drawdown",
            value = textOutput("max_dd", inline = TRUE),
            showcase = bsicons::bs_icon("graph-down"),
            theme = "secondary"
          )
        ),

        # Charts
        layout_columns(
          col_widths = c(8, 4),
          card(
            card_header("Portfolio Performance"),
            card_body(
              plotlyOutput("performance_chart", height = "350px")
            )
          ),
          card(
            card_header("Current Allocation"),
            card_body(
              plotlyOutput("allocation_pie", height = "350px")
            )
          )
        )
      )
    )
  ),

  # Risk Analysis Panel
  nav_panel(
    title = "Risk Analysis",
    icon = bsicons::bs_icon("shield-check"),

    layout_columns(
      col_widths = c(6, 6),

      card(
        card_header("Return Distribution"),
        card_body(
          plotlyOutput("return_histogram", height = "320px")
        )
      ),
      card(
        card_header("Rolling Volatility (20-day)"),
        card_body(
          plotlyOutput("rolling_vol_chart", height = "320px")
        )
      )
    ),

    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Correlation Matrix"),
        card_body(
          plotlyOutput("correlation_heatmap", height = "350px")
        )
      ),
      card(
        card_header("Risk Contribution by Asset"),
        card_body(
          plotlyOutput("risk_contribution", height = "350px")
        )
      )
    )
  ),

  # Monte Carlo Panel
  nav_panel(
    title = "Monte Carlo",
    icon = bsicons::bs_icon("dice-5"),

    card(
      card_body(
        class = "py-2",
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          numericInput("mc_simulations", "Simulations", value = 500, min = 100, max = 2000, step = 100),
          numericInput("mc_days", "Forecast Days", value = 252, min = 21, max = 504, step = 21),
          numericInput("mc_initial", "Initial Value ($)", value = 100000, min = 1000, step = 1000),
          actionButton("run_mc", "Run Simulation", class = "btn-primary w-100 mt-4")
        )
      )
    ),

    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Simulated Portfolio Paths"),
        card_body(
          plotlyOutput("mc_paths", height = "400px")
        )
      ),
      card(
        card_header("Terminal Value Distribution"),
        card_body(
          plotlyOutput("mc_distribution", height = "400px")
        )
      )
    ),

    card(
      card_header("Monte Carlo Summary Statistics"),
      card_body(
        DTOutput("mc_summary_table")
      )
    )
  ),

  # Asset Analysis Panel
  nav_panel(
    title = "Asset Analysis",
    icon = bsicons::bs_icon("bar-chart"),

    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Individual Asset Performance"),
        card_body(
          plotlyOutput("asset_performance", height = "350px")
        )
      ),
      card(
        card_header("Asset Statistics"),
        card_body(
          DTOutput("asset_stats_table")
        )
      )
    ),

    card(
      card_header("Daily Returns by Asset"),
      card_body(
        plotlyOutput("returns_boxplot", height = "300px")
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
        card_header("About This Application"),
        card_body(
          h4("Portfolio Risk Analyzer"),
          p("A comprehensive financial analytics tool demonstrating quantitative
            risk management and portfolio optimization techniques."),
          h5("Features"),
          tags$ul(
            tags$li("Interactive portfolio weight adjustment"),
            tags$li("Real-time risk metric calculation"),
            tags$li("Monte Carlo simulation for forward-looking analysis"),
            tags$li("Correlation and risk contribution analysis")
          )
        )
      ),
      card(
        card_header("Risk Metrics Explained"),
        card_body(
          tags$dl(
            tags$dt("Value at Risk (VaR)"),
            tags$dd("Maximum expected loss at a given confidence level"),
            tags$dt("Conditional VaR (CVaR)"),
            tags$dd("Expected loss when VaR threshold is breached"),
            tags$dt("Sharpe Ratio"),
            tags$dd("Risk-adjusted return: (Return - Rf) / Volatility"),
            tags$dt("Maximum Drawdown"),
            tags$dd("Largest peak-to-trough decline in portfolio value")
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

  # Get current weights (normalized)
  current_weights <- reactive({
    weights <- sapply(SYMBOLS, function(sym) input[[paste0("weight_", sym)]])
    total <- sum(weights)
    if (total == 0) return(rep(1/length(SYMBOLS), length(SYMBOLS)))
    weights / total
  })

  # Portfolio returns
  portfolio_returns <- reactive({
    portfolio_return(returns_matrix, current_weights())
  })

  # Weight summary
  output$weight_summary <- renderText({
    weights <- sapply(SYMBOLS, function(sym) input[[paste0("weight_", sym)]])
    paste0("Total: ", sum(weights), "%\n",
           if (sum(weights) != 100) "(Will be normalized)" else "(Balanced)")
  })

  # Equal weight button
  observeEvent(input$equal_weight, {
    lapply(SYMBOLS, function(sym) {
      updateSliderInput(session, paste0("weight_", sym), value = 20)
    })
  })

  # Optimize Sharpe button
  observeEvent(input$optimize_sharpe, {
    # Simple optimization: higher weight to better Sharpe assets
    individual_sharpes <- sapply(1:ncol(returns_matrix), function(i) {
      calculate_sharpe(returns_matrix[, i])
    })

    # Convert to weights (positive Sharpe = higher weight)
    sharpe_adj <- pmax(0, individual_sharpes)
    if (sum(sharpe_adj) == 0) sharpe_adj <- rep(1, length(sharpe_adj))
    opt_weights <- round(sharpe_adj / sum(sharpe_adj) * 100)

    # Adjust to sum to 100
    opt_weights[1] <- opt_weights[1] + (100 - sum(opt_weights))

    for (i in seq_along(SYMBOLS)) {
      updateSliderInput(session, paste0("weight_", SYMBOLS[i]), value = opt_weights[i])
    }
  })

  # Risk metrics
  output$annual_return <- renderText({
    ret <- mean(portfolio_returns(), na.rm = TRUE) * 252
    paste0(sprintf("%+.1f", ret * 100), "%")
  })

  output$volatility <- renderText({
    vol <- sd(portfolio_returns(), na.rm = TRUE) * sqrt(252)
    paste0(sprintf("%.1f", vol * 100), "%")
  })

  output$sharpe <- renderText({
    sprintf("%.2f", calculate_sharpe(portfolio_returns()))
  })

  output$var_95 <- renderText({
    var <- calculate_var(portfolio_returns(), 0.95)
    paste0(sprintf("%.2f", var * 100), "%")
  })

  output$max_dd <- renderText({
    dd <- calculate_max_drawdown(portfolio_returns())
    paste0(sprintf("%.1f", dd * 100), "%")
  })

  # Performance chart
  output$performance_chart <- renderPlotly({
    port_returns <- portfolio_returns()
    cum_returns <- cumprod(1 + port_returns)

    plot_data <- data.frame(
      date = returns_wide[["date"]],
      value = cum_returns
    )

    plot_ly(plot_data, x = ~date, y = ~value, type = "scatter", mode = "lines",
            line = list(color = "#1B4965", width = 2),
            fill = "tozeroy", fillcolor = "rgba(27, 73, 101, 0.1)",
            hovertemplate = "Date: %{x}<br>Value: %{y:.2f}<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Cumulative Return (Starting at 1)", gridcolor = "#f0f0f0"),
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Allocation pie
  output$allocation_pie <- renderPlotly({
    weights <- current_weights()

    plot_ly(labels = SYMBOLS, values = weights * 100, type = "pie",
            marker = list(colors = c("#1B4965", "#5FA8D3", "#18BC9C", "#F39C12", "#E74C3C")),
            textinfo = "label+percent",
            hovertemplate = "%{label}<br>%{value:.1f}%<extra></extra>") %>%
      layout(showlegend = FALSE) %>%
      config(displayModeBar = FALSE)
  })

  # Return histogram
  output$return_histogram <- renderPlotly({
    port_returns <- portfolio_returns()
    var_95 <- -calculate_var(port_returns, 0.95)

    plot_ly(x = port_returns * 100, type = "histogram", nbinsx = 50,
            marker = list(color = "#5FA8D3", line = list(color = "#1B4965", width = 1)),
            hovertemplate = "Return: %{x:.2f}%<br>Count: %{y}<extra></extra>") %>%
      add_segments(x = var_95 * 100, xend = var_95 * 100, y = 0, yend = 50,
                   line = list(color = "#E74C3C", dash = "dash", width = 2),
                   name = "VaR 95%") %>%
      layout(
        xaxis = list(title = "Daily Return (%)", gridcolor = "#f0f0f0"),
        yaxis = list(title = "Frequency", gridcolor = "#f0f0f0"),
        plot_bgcolor = "white",
        showlegend = TRUE,
        legend = list(x = 0.02, y = 0.98)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Rolling volatility
  output$rolling_vol_chart <- renderPlotly({
    port_returns <- portfolio_returns()
    rolling <- calculate_rolling_metrics(port_returns, window = 20)

    if (is.null(rolling)) {
      return(plot_ly() %>% layout(title = "Insufficient data"))
    }

    plot_data <- data.frame(
      date = returns_wide[["date"]][rolling$index + 1],
      volatility = rolling$volatility * 100
    )

    plot_ly(plot_data, x = ~date, y = ~volatility, type = "scatter", mode = "lines",
            line = list(color = "#F39C12", width = 2),
            hovertemplate = "Date: %{x}<br>Volatility: %{y:.1f}%<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Annualized Volatility (%)", gridcolor = "#f0f0f0"),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Correlation heatmap
  output$correlation_heatmap <- renderPlotly({
    cor_matrix <- calculate_correlation(returns_matrix)

    plot_ly(x = SYMBOLS, y = SYMBOLS, z = cor_matrix, type = "heatmap",
            colorscale = list(
              list(0, "#E74C3C"),
              list(0.5, "#FFFFFF"),
              list(1, "#18BC9C")
            ),
            zmin = -1, zmax = 1,
            hovertemplate = "%{x} vs %{y}<br>Correlation: %{z:.2f}<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "", autorange = "reversed")
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Risk contribution
  output$risk_contribution <- renderPlotly({
    weights <- current_weights()
    cov_matrix <- cov(returns_matrix, use = "pairwise.complete.obs")

    # Marginal risk contribution
    port_vol <- sqrt(t(weights) %*% cov_matrix %*% weights)
    mrc <- as.vector(cov_matrix %*% weights) / as.numeric(port_vol)
    risk_contrib <- weights * mrc
    risk_contrib_pct <- risk_contrib / sum(risk_contrib) * 100

    plot_ly(x = SYMBOLS, y = risk_contrib_pct, type = "bar",
            marker = list(color = c("#1B4965", "#5FA8D3", "#18BC9C", "#F39C12", "#E74C3C")),
            hovertemplate = "%{x}<br>Risk Contribution: %{y:.1f}%<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Risk Contribution (%)", gridcolor = "#f0f0f0"),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Monte Carlo simulation
  mc_results <- reactiveVal(NULL)

  observeEvent(input$run_mc, {
    showNotification("Running Monte Carlo simulation...", type = "message", duration = 2)

    results <- monte_carlo_simulation(
      returns_matrix,
      current_weights(),
      n_simulations = input$mc_simulations,
      n_days = input$mc_days
    )

    mc_results(results * input$mc_initial)
  })

  # MC paths chart
  output$mc_paths <- renderPlotly({
    results <- mc_results()

    if (is.null(results)) {
      return(plot_ly() %>%
        layout(
          title = "Click 'Run Simulation' to generate results",
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE)
        ))
    }

    # Calculate percentiles
    p5 <- apply(results, 2, quantile, 0.05)
    p25 <- apply(results, 2, quantile, 0.25)
    p50 <- apply(results, 2, quantile, 0.50)
    p75 <- apply(results, 2, quantile, 0.75)
    p95 <- apply(results, 2, quantile, 0.95)

    days <- 0:(ncol(results) - 1)

    plot_ly() %>%
      add_ribbons(x = days, ymin = p5, ymax = p95, fillcolor = "rgba(27, 73, 101, 0.2)",
                  line = list(color = "transparent"), name = "5-95%") %>%
      add_ribbons(x = days, ymin = p25, ymax = p75, fillcolor = "rgba(27, 73, 101, 0.3)",
                  line = list(color = "transparent"), name = "25-75%") %>%
      add_lines(x = days, y = p50, line = list(color = "#1B4965", width = 2),
               name = "Median") %>%
      layout(
        xaxis = list(title = "Days", gridcolor = "#f0f0f0"),
        yaxis = list(title = "Portfolio Value ($)", gridcolor = "#f0f0f0", tickformat = "$,.0f"),
        plot_bgcolor = "white",
        legend = list(orientation = "h", y = -0.15)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # MC distribution
  output$mc_distribution <- renderPlotly({
    results <- mc_results()

    if (is.null(results)) {
      return(plot_ly() %>% layout(title = "Run simulation first"))
    }

    terminal_values <- results[, ncol(results)]

    plot_ly(x = terminal_values, type = "histogram", nbinsx = 30,
            marker = list(color = "#5FA8D3"),
            hovertemplate = "Value: $%{x:,.0f}<br>Count: %{y}<extra></extra>") %>%
      add_segments(x = input$mc_initial, xend = input$mc_initial, y = 0, yend = 100,
                   line = list(color = "#1B4965", dash = "dash", width = 2),
                   name = "Initial Value") %>%
      layout(
        xaxis = list(title = "Terminal Value ($)", tickformat = "$,.0f", gridcolor = "#f0f0f0"),
        yaxis = list(title = "Frequency", gridcolor = "#f0f0f0"),
        plot_bgcolor = "white",
        showlegend = TRUE
      ) %>%
      config(displayModeBar = FALSE)
  })

  # MC summary table
  output$mc_summary_table <- renderDT({
    results <- mc_results()

    if (is.null(results)) {
      return(datatable(data.frame(Message = "Run simulation to see results"), options = list(dom = 't')))
    }

    terminal <- results[, ncol(results)]
    initial <- input$mc_initial

    summary_data <- data.frame(
      Metric = c("Mean Terminal Value", "Median Terminal Value", "5th Percentile",
                 "95th Percentile", "Probability of Loss", "Expected Return"),
      Value = c(
        paste0("$", format(round(mean(terminal)), big.mark = ",")),
        paste0("$", format(round(median(terminal)), big.mark = ",")),
        paste0("$", format(round(quantile(terminal, 0.05)), big.mark = ",")),
        paste0("$", format(round(quantile(terminal, 0.95)), big.mark = ",")),
        paste0(round(mean(terminal < initial) * 100, 1), "%"),
        paste0(sprintf("%+.1f", (mean(terminal) / initial - 1) * 100), "%")
      ),
      stringsAsFactors = FALSE
    )

    datatable(summary_data, options = list(dom = 't', ordering = FALSE),
              rownames = FALSE, class = "compact")
  })

  # Asset performance
  output$asset_performance <- renderPlotly({
    prices_normalized <- stock_data %>%
      group_by(symbol) %>%
      mutate(normalized = price / first(price)) %>%
      ungroup()

    plot_ly(prices_normalized, x = ~date, y = ~normalized, color = ~symbol,
            colors = c("#1B4965", "#5FA8D3", "#18BC9C", "#F39C12", "#E74C3C"),
            type = "scatter", mode = "lines",
            hovertemplate = "%{fullData.name}<br>Date: %{x}<br>Return: %{y:.2f}x<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Normalized Price (Starting at 1)", gridcolor = "#f0f0f0"),
        plot_bgcolor = "white",
        legend = list(orientation = "h", y = -0.15)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Asset stats table
  output$asset_stats_table <- renderDT({
    stats <- sapply(1:ncol(returns_matrix), function(i) {
      r <- returns_matrix[, i]
      c(
        Return = mean(r, na.rm = TRUE) * 252 * 100,
        Volatility = sd(r, na.rm = TRUE) * sqrt(252) * 100,
        Sharpe = calculate_sharpe(r),
        MaxDD = calculate_max_drawdown(r) * 100
      )
    })

    stats_df <- data.frame(
      Asset = SYMBOLS,
      `Annual Return (%)` = sprintf("%.1f", stats["Return", ]),
      `Volatility (%)` = sprintf("%.1f", stats["Volatility", ]),
      `Sharpe Ratio` = sprintf("%.2f", stats["Sharpe", ]),
      `Max Drawdown (%)` = sprintf("%.1f", stats["MaxDD", ]),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    datatable(stats_df, options = list(dom = 't', ordering = TRUE),
              rownames = FALSE, class = "compact")
  })

  # Returns boxplot
  output$returns_boxplot <- renderPlotly({
    returns_long <- returns_wide %>%
      pivot_longer(-date, names_to = "symbol", values_to = "return") %>%
      mutate(return = return * 100)

    plot_ly(returns_long, x = ~symbol, y = ~return, color = ~symbol,
            colors = c("#1B4965", "#5FA8D3", "#18BC9C", "#F39C12", "#E74C3C"),
            type = "box",
            hovertemplate = "%{y:.2f}%<extra>%{x}</extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Daily Return (%)", gridcolor = "#f0f0f0"),
        plot_bgcolor = "white",
        showlegend = FALSE
      ) %>%
      config(displayModeBar = FALSE)
  })
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
