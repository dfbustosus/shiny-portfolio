# Statistics Module
# Provides summary statistics and column analysis

library(shiny)
library(dplyr)

# Module UI
statistics_ui <- function(id) {
  ns <- NS(id)

  card(
    card_header("Summary Statistics"),
    card_body(
      tabsetPanel(
        id = ns("stats_tabs"),
        tabPanel(
          "Overview",
          value = "overview",
          div(class = "mt-3", DTOutput(ns("overview_table")))
        ),
        tabPanel(
          "Numeric Columns",
          value = "numeric",
          div(class = "mt-3", DTOutput(ns("numeric_stats")))
        ),
        tabPanel(
          "Categorical Columns",
          value = "categorical",
          div(class = "mt-3", DTOutput(ns("categorical_stats")))
        )
      )
    )
  )
}

# Module Server
statistics_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # Column type analysis
    column_types <- reactive({
      req(data())
      df <- data()

      data.frame(
        Column = names(df),
        Type = sapply(df, function(x) {
          if (is.numeric(x)) "Numeric"
          else if (is.factor(x)) "Factor"
          else if (is.character(x)) "Character"
          else if (inherits(x, "Date")) "Date"
          else if (inherits(x, "POSIXt")) "DateTime"
          else class(x)[1]
        }),
        `Non-NA` = sapply(df, function(x) sum(!is.na(x))),
        `NA Count` = sapply(df, function(x) sum(is.na(x))),
        `NA %` = sapply(df, function(x) round(mean(is.na(x)) * 100, 1)),
        `Unique` = sapply(df, function(x) length(unique(x))),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    })

    # Overview table
    output$overview_table <- renderDT({
      req(column_types())
      datatable(
        column_types(),
        options = list(
          pageLength = 10,
          dom = 't',
          scrollX = TRUE
        ),
        rownames = FALSE,
        class = "display compact"
      )
    })

    # Numeric statistics
    output$numeric_stats <- renderDT({
      req(data())
      df <- data()

      numeric_cols <- names(df)[sapply(df, is.numeric)]

      if (length(numeric_cols) == 0) {
        return(datatable(
          data.frame(Message = "No numeric columns found"),
          options = list(dom = 't'),
          rownames = FALSE
        ))
      }

      stats <- data.frame(
        Column = numeric_cols,
        Min = sapply(df[numeric_cols], function(x) round(min(x, na.rm = TRUE), 2)),
        Q1 = sapply(df[numeric_cols], function(x) round(quantile(x, 0.25, na.rm = TRUE), 2)),
        Median = sapply(df[numeric_cols], function(x) round(median(x, na.rm = TRUE), 2)),
        Mean = sapply(df[numeric_cols], function(x) round(mean(x, na.rm = TRUE), 2)),
        Q3 = sapply(df[numeric_cols], function(x) round(quantile(x, 0.75, na.rm = TRUE), 2)),
        Max = sapply(df[numeric_cols], function(x) round(max(x, na.rm = TRUE), 2)),
        SD = sapply(df[numeric_cols], function(x) round(sd(x, na.rm = TRUE), 2)),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

      datatable(
        stats,
        options = list(
          pageLength = 10,
          dom = 't',
          scrollX = TRUE
        ),
        rownames = FALSE,
        class = "display compact"
      )
    })

    # Categorical statistics
    output$categorical_stats <- renderDT({
      req(data())
      df <- data()

      cat_cols <- names(df)[sapply(df, function(x) is.character(x) | is.factor(x))]

      if (length(cat_cols) == 0) {
        return(datatable(
          data.frame(Message = "No categorical columns found"),
          options = list(dom = 't'),
          rownames = FALSE
        ))
      }

      stats <- data.frame(
        Column = cat_cols,
        `Unique Values` = sapply(df[cat_cols], function(x) length(unique(x))),
        `Most Common` = sapply(df[cat_cols], function(x) {
          tbl <- sort(table(x), decreasing = TRUE)
          if (length(tbl) > 0) names(tbl)[1] else NA
        }),
        `Most Common Count` = sapply(df[cat_cols], function(x) {
          tbl <- sort(table(x), decreasing = TRUE)
          if (length(tbl) > 0) as.integer(tbl[1]) else NA
        }),
        `Most Common %` = sapply(df[cat_cols], function(x) {
          tbl <- sort(table(x), decreasing = TRUE)
          if (length(tbl) > 0) round(tbl[1] / length(x) * 100, 1) else NA
        }),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

      datatable(
        stats,
        options = list(
          pageLength = 10,
          dom = 't',
          scrollX = TRUE
        ),
        rownames = FALSE,
        class = "display compact"
      )
    })

    # Return column info for other modules
    return(column_types)
  })
}
