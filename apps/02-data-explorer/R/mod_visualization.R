# Visualization Module
# Dynamic visualization with multiple chart types

library(shiny)
library(plotly)
library(ggplot2)
library(dplyr)

# Color palette
COLORS <- c("#2C3E50", "#18BC9C", "#3498DB", "#F39C12", "#E74C3C", "#9B59B6", "#1ABC9C", "#34495E")

# Module UI
visualization_ui <- function(id) {
  ns <- NS(id)

  card(
    card_header(
      class = "d-flex justify-content-between align-items-center",
      span("Visualization"),
      actionButton(ns("refresh"), "Refresh", class = "btn-sm btn-outline-secondary", icon = icon("refresh"))
    ),
    card_body(
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        selectInput(
          ns("chart_type"),
          "Chart Type",
          choices = c(
            "Histogram" = "histogram",
            "Scatter Plot" = "scatter",
            "Box Plot" = "boxplot",
            "Bar Chart" = "bar",
            "Line Chart" = "line",
            "Density Plot" = "density",
            "Correlation Heatmap" = "correlation"
          ),
          selected = "histogram"
        ),
        uiOutput(ns("x_var_ui")),
        uiOutput(ns("y_var_ui")),
        uiOutput(ns("color_var_ui"))
      ),
      hr(),
      plotlyOutput(ns("plot"), height = "450px")
    )
  )
}

# Module Server
visualization_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Get numeric columns
    numeric_cols <- reactive({
      req(data())
      names(data())[sapply(data(), is.numeric)]
    })

    # Get categorical columns
    categorical_cols <- reactive({
      req(data())
      names(data())[sapply(data(), function(x) is.character(x) | is.factor(x))]
    })

    # Get all columns
    all_cols <- reactive({
      req(data())
      names(data())
    })

    # X variable selector
    output$x_var_ui <- renderUI({
      req(data())

      choices <- if (input$chart_type %in% c("histogram", "density", "boxplot")) {
        numeric_cols()
      } else if (input$chart_type == "bar") {
        categorical_cols()
      } else if (input$chart_type == "correlation") {
        NULL
      } else {
        all_cols()
      }

      if (is.null(choices) || length(choices) == 0) {
        return(NULL)
      }

      selectInput(
        ns("x_var"),
        "X Variable",
        choices = choices,
        selected = choices[1]
      )
    })

    # Y variable selector
    output$y_var_ui <- renderUI({
      if (input$chart_type %in% c("histogram", "density", "correlation")) {
        return(NULL)
      }

      req(data())

      choices <- if (input$chart_type %in% c("scatter", "line")) {
        numeric_cols()
      } else if (input$chart_type == "boxplot") {
        c("None" = "", categorical_cols())
      } else if (input$chart_type == "bar") {
        c("Count" = "", numeric_cols())
      } else {
        numeric_cols()
      }

      if (length(choices) == 0) return(NULL)

      selected <- if (length(choices) > 1 && choices[1] != "") choices[2] else choices[1]

      selectInput(
        ns("y_var"),
        "Y Variable",
        choices = choices,
        selected = selected
      )
    })

    # Color variable selector
    output$color_var_ui <- renderUI({
      if (input$chart_type %in% c("correlation")) {
        return(NULL)
      }

      req(data())
      choices <- c("None" = "", categorical_cols())

      selectInput(
        ns("color_var"),
        "Color By",
        choices = choices,
        selected = ""
      )
    })

    # Main plot
    output$plot <- renderPlotly({
      req(data())
      input$refresh
      df <- data()

      tryCatch({
        # Histogram
        if (input$chart_type == "histogram") {
          req(input$x_var)
          req(input$x_var %in% names(df))

          if (!is.null(input$color_var) && input$color_var != "" && input$color_var %in% names(df)) {
            p <- plot_ly(df, x = ~get(input$x_var), color = ~get(input$color_var),
                        colors = COLORS, type = "histogram", alpha = 0.7) %>%
              layout(barmode = "overlay")
          } else {
            p <- plot_ly(df, x = ~get(input$x_var), type = "histogram",
                        marker = list(color = COLORS[1]))
          }

          p <- p %>% layout(
            xaxis = list(title = input$x_var),
            yaxis = list(title = "Count")
          )
        }

        # Scatter plot
        else if (input$chart_type == "scatter") {
          req(input$x_var, input$y_var)
          req(input$x_var %in% names(df), input$y_var %in% names(df))

          if (!is.null(input$color_var) && input$color_var != "" && input$color_var %in% names(df)) {
            p <- plot_ly(df, x = ~get(input$x_var), y = ~get(input$y_var),
                        color = ~get(input$color_var), colors = COLORS,
                        type = "scatter", mode = "markers",
                        marker = list(size = 8, opacity = 0.7))
          } else {
            p <- plot_ly(df, x = ~get(input$x_var), y = ~get(input$y_var),
                        type = "scatter", mode = "markers",
                        marker = list(color = COLORS[1], size = 8, opacity = 0.7))
          }

          p <- p %>% layout(
            xaxis = list(title = input$x_var),
            yaxis = list(title = input$y_var)
          )
        }

        # Box plot
        else if (input$chart_type == "boxplot") {
          req(input$x_var)
          req(input$x_var %in% names(df))

          if (!is.null(input$y_var) && input$y_var != "" && input$y_var %in% names(df)) {
            p <- plot_ly(df, y = ~get(input$x_var), x = ~get(input$y_var),
                        color = ~get(input$y_var), colors = COLORS,
                        type = "box")
            p <- p %>% layout(
              xaxis = list(title = input$y_var),
              yaxis = list(title = input$x_var),
              showlegend = FALSE
            )
          } else {
            p <- plot_ly(df, y = ~get(input$x_var), type = "box",
                        marker = list(color = COLORS[1]),
                        line = list(color = COLORS[1]))
            p <- p %>% layout(yaxis = list(title = input$x_var))
          }
        }

        # Bar chart
        else if (input$chart_type == "bar") {
          req(input$x_var)
          req(input$x_var %in% names(df))

          if (!is.null(input$y_var) && input$y_var != "" && input$y_var %in% names(df)) {
            agg_df <- df %>%
              group_by(across(all_of(input$x_var))) %>%
              summarise(value = sum(get(input$y_var), na.rm = TRUE), .groups = "drop")
            y_title <- paste("Sum of", input$y_var)
          } else {
            agg_df <- df %>%
              group_by(across(all_of(input$x_var))) %>%
              summarise(value = n(), .groups = "drop")
            y_title <- "Count"
          }

          p <- plot_ly(agg_df, x = ~get(input$x_var), y = ~value, type = "bar",
                      marker = list(color = COLORS[2])) %>%
            layout(
              xaxis = list(title = input$x_var),
              yaxis = list(title = y_title)
            )
        }

        # Line chart
        else if (input$chart_type == "line") {
          req(input$x_var, input$y_var)
          req(input$x_var %in% names(df), input$y_var %in% names(df))

          sorted_df <- df %>% arrange(get(input$x_var))

          if (!is.null(input$color_var) && input$color_var != "" && input$color_var %in% names(df)) {
            p <- plot_ly(sorted_df, x = ~get(input$x_var), y = ~get(input$y_var),
                        color = ~get(input$color_var), colors = COLORS,
                        type = "scatter", mode = "lines+markers")
          } else {
            p <- plot_ly(sorted_df, x = ~get(input$x_var), y = ~get(input$y_var),
                        type = "scatter", mode = "lines+markers",
                        line = list(color = COLORS[1]),
                        marker = list(color = COLORS[1]))
          }

          p <- p %>% layout(
            xaxis = list(title = input$x_var),
            yaxis = list(title = input$y_var)
          )
        }

        # Density plot
        else if (input$chart_type == "density") {
          req(input$x_var)
          req(input$x_var %in% names(df))

          if (!is.null(input$color_var) && input$color_var != "" && input$color_var %in% names(df)) {
            groups <- unique(df[[input$color_var]])
            p <- plot_ly()
            for (i in seq_along(groups)) {
              group_data <- df[df[[input$color_var]] == groups[i], input$x_var]
              if (length(group_data) > 1) {
                dens <- density(group_data, na.rm = TRUE)
                p <- p %>% add_lines(x = dens$x, y = dens$y, name = as.character(groups[i]),
                                    line = list(color = COLORS[(i - 1) %% length(COLORS) + 1]))
              }
            }
          } else {
            dens <- density(df[[input$x_var]], na.rm = TRUE)
            p <- plot_ly(x = dens$x, y = dens$y, type = "scatter", mode = "lines",
                        fill = "tozeroy", line = list(color = COLORS[1]),
                        fillcolor = paste0(COLORS[1], "40"))
          }

          p <- p %>% layout(
            xaxis = list(title = input$x_var),
            yaxis = list(title = "Density")
          )
        }

        # Correlation heatmap
        else if (input$chart_type == "correlation") {
          num_df <- df[, sapply(df, is.numeric), drop = FALSE]

          if (ncol(num_df) < 2) {
            p <- plot_ly() %>%
              layout(
                title = "Need at least 2 numeric columns for correlation",
                xaxis = list(visible = FALSE),
                yaxis = list(visible = FALSE)
              )
          } else {
            cor_matrix <- cor(num_df, use = "pairwise.complete.obs")

            p <- plot_ly(
              x = colnames(cor_matrix),
              y = rownames(cor_matrix),
              z = cor_matrix,
              type = "heatmap",
              colorscale = list(
                list(0, "#E74C3C"),
                list(0.5, "#FFFFFF"),
                list(1, "#18BC9C")
              ),
              zmin = -1,
              zmax = 1
            ) %>%
              layout(
                xaxis = list(tickangle = 45),
                yaxis = list(autorange = "reversed")
              )
          }
        }

        else {
          p <- plot_ly() %>%
            layout(title = "Select chart type and variables")
        }

        # Common layout settings
        p %>%
          layout(
            plot_bgcolor = "white",
            paper_bgcolor = "white",
            margin = list(l = 60, r = 20, t = 40, b = 60)
          ) %>%
          config(displayModeBar = TRUE, displaylogo = FALSE)

      }, error = function(e) {
        plot_ly() %>%
          layout(
            title = paste("Error:", e$message),
            xaxis = list(visible = FALSE),
            yaxis = list(visible = FALSE)
          )
      })
    })
  })
}
