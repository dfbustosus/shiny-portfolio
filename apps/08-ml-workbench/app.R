# Machine Learning Workbench
# Interactive ML model training and comparison
#
# Skills demonstrated:
# - ML workflow implementation
# - Model comparison and evaluation
# - Cross-validation
# - Feature importance analysis
# - Interactive parameter tuning

library(shiny)
library(bslib)
library(bsicons)
library(plotly)
library(dplyr)
library(tidyr)
library(DT)

# Source ML functions
source("R/ml_functions.R")

# Available datasets
DATASETS <- get_available_datasets()

# Check if rpart is available
HAS_RPART <- requireNamespace("rpart", quietly = TRUE)

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "ML Workbench",
  id = "nav",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#6C5CE7",
    secondary = "#A29BFE",
    success = "#00B894",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  # Data & Setup Panel
  nav_panel(
    title = "Data Setup",
    icon = bsicons::bs_icon("database"),

    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        title = "Configuration",

        selectInput(
          "dataset",
          "Select Dataset",
          choices = setNames(names(DATASETS), sapply(DATASETS, function(x) x$name)),
          selected = "iris"
        ),

        hr(),

        uiOutput("feature_selector"),

        hr(),

        sliderInput(
          "train_ratio",
          "Training Set Ratio",
          min = 0.5, max = 0.9, value = 0.7, step = 0.05
        ),

        numericInput(
          "random_seed",
          "Random Seed",
          value = 42, min = 1, max = 9999
        ),

        hr(),

        actionButton("prepare_data", "Prepare Data", class = "btn-primary w-100")
      ),

      # Main content
      layout_column_wrap(
        width = 1,

        # Data overview cards
        layout_column_wrap(
          width = 1/4,
          fill = FALSE,
          value_box(
            title = "Total Samples",
            value = textOutput("n_samples", inline = TRUE),
            showcase = bsicons::bs_icon("collection"),
            theme = "primary"
          ),
          value_box(
            title = "Features",
            value = textOutput("n_features", inline = TRUE),
            showcase = bsicons::bs_icon("columns"),
            theme = "info"
          ),
          value_box(
            title = "Training Set",
            value = textOutput("n_train", inline = TRUE),
            showcase = bsicons::bs_icon("mortarboard"),
            theme = "success"
          ),
          value_box(
            title = "Test Set",
            value = textOutput("n_test", inline = TRUE),
            showcase = bsicons::bs_icon("clipboard-check"),
            theme = "warning"
          )
        ),

        # Data preview
        layout_columns(
          col_widths = c(7, 5),
          card(
            card_header("Data Preview"),
            card_body(
              DTOutput("data_preview")
            )
          ),
          card(
            card_header("Target Distribution"),
            card_body(
              plotlyOutput("target_distribution", height = "300px")
            )
          )
        ),

        # Feature correlations
        card(
          card_header("Feature Correlations"),
          card_body(
            plotlyOutput("correlation_plot", height = "350px")
          )
        )
      )
    )
  ),

  # Model Training Panel
  nav_panel(
    title = "Train Models",
    icon = bsicons::bs_icon("cpu"),

    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        title = "Model Selection",

        checkboxGroupInput(
          "models",
          "Select Models to Train",
          choices = c(
            "Linear/Logistic Regression" = "linear",
            "Decision Tree" = "tree",
            "K-Nearest Neighbors" = "knn"
          ),
          selected = c("linear", "knn")
        ),

        hr(),

        # KNN parameters
        conditionalPanel(
          condition = "input.models.includes('knn')",
          sliderInput("knn_k", "KNN: Number of Neighbors (k)",
                     min = 1, max = 15, value = 5, step = 2)
        ),

        # Tree parameters
        conditionalPanel(
          condition = "input.models.includes('tree')",
          sliderInput("tree_depth", "Tree: Max Depth",
                     min = 2, max = 10, value = 5, step = 1)
        ),

        hr(),

        actionButton("train_models", "Train Models", class = "btn-success w-100 mb-2"),
        actionButton("clear_results", "Clear Results", class = "btn-outline-secondary w-100")
      ),

      # Results
      layout_column_wrap(
        width = 1,

        # Status message
        uiOutput("training_status"),

        # Model comparison
        card(
          card_header("Model Performance Comparison"),
          card_body(
            plotlyOutput("model_comparison", height = "350px")
          )
        ),

        # Detailed metrics table
        card(
          card_header("Detailed Metrics"),
          card_body(
            DTOutput("metrics_table")
          )
        )
      )
    )
  ),

  # Model Analysis Panel
  nav_panel(
    title = "Analysis",
    icon = bsicons::bs_icon("graph-up"),

    layout_columns(
      col_widths = c(6, 6),

      card(
        card_header("Feature Importance"),
        card_body(
          selectInput("importance_model", "Select Model", choices = NULL),
          plotlyOutput("feature_importance", height = "300px")
        )
      ),

      card(
        card_header(
          uiOutput("confusion_or_residual_title")
        ),
        card_body(
          selectInput("analysis_model", "Select Model", choices = NULL),
          plotlyOutput("confusion_or_residual", height = "300px")
        )
      )
    ),

    card(
      card_header("Actual vs Predicted"),
      card_body(
        plotlyOutput("actual_vs_predicted", height = "350px")
      )
    )
  ),

  # Predictions Panel
  nav_panel(
    title = "Predict",
    icon = bsicons::bs_icon("magic"),

    card(
      card_header("Make Predictions"),
      card_body(
        selectInput("predict_model", "Select Trained Model", choices = NULL, width = "300px"),

        hr(),

        uiOutput("prediction_inputs"),

        hr(),

        actionButton("make_prediction", "Predict", class = "btn-primary"),

        hr(),

        uiOutput("prediction_result")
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
          h4("Machine Learning Workbench"),
          p("An interactive tool for training and comparing machine learning models
            on various datasets."),
          h5("Features"),
          tags$ul(
            tags$li("Multiple dataset support"),
            tags$li("Train/test splitting with custom ratios"),
            tags$li("Multiple model types (Linear, Tree, KNN)"),
            tags$li("Performance comparison visualizations"),
            tags$li("Feature importance analysis"),
            tags$li("Interactive predictions")
          )
        )
      ),
      card(
        card_header("Implemented Models"),
        card_body(
          tags$dl(
            tags$dt("Linear/Logistic Regression"),
            tags$dd("Classic parametric model for regression and classification"),
            tags$dt("Decision Tree"),
            tags$dd("Non-parametric model using recursive partitioning"),
            tags$dt("K-Nearest Neighbors"),
            tags$dd("Instance-based learning using distance metrics")
          ),
          h5("Evaluation Metrics"),
          tags$ul(
            tags$li(tags$strong("Regression:"), " RMSE, MAE, R², MAPE"),
            tags$li(tags$strong("Classification:"), " Accuracy, Precision, Recall, F1")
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

  # Reactive values
  loaded_data <- reactiveVal(NULL)
  split_data <- reactiveVal(NULL)
  trained_models <- reactiveVal(list())
  model_results <- reactiveVal(list())
  problem_type <- reactiveVal("classification")

  # Feature selector
  output$feature_selector <- renderUI({
    req(input$dataset)
    dataset_info <- DATASETS[[input$dataset]]$loader()

    checkboxGroupInput(
      "selected_features",
      "Select Features",
      choices = dataset_info$features,
      selected = dataset_info$features
    )
  })

  # Load and prepare data
  observeEvent(input$prepare_data, {
    req(input$dataset, input$selected_features)

    dataset_info <- DATASETS[[input$dataset]]$loader()
    data <- dataset_info$data
    target <- dataset_info$target
    features <- input$selected_features

    # Set problem type
    problem_type(DATASETS[[input$dataset]]$type)

    # Store loaded data
    loaded_data(list(
      data = data,
      target = target,
      features = features
    ))

    # Create train/test split
    splits <- train_test_split(data, input$train_ratio, input$random_seed)
    split_data(splits)

    # Clear previous models
    trained_models(list())
    model_results(list())

    showNotification("Data prepared successfully!", type = "message")
  })

  # Data overview outputs
  output$n_samples <- renderText({
    if (is.null(loaded_data())) return("0")
    nrow(loaded_data()$data)
  })

  output$n_features <- renderText({
    if (is.null(loaded_data())) return("0")
    length(loaded_data()$features)
  })

  output$n_train <- renderText({
    if (is.null(split_data())) return("0")
    nrow(split_data()$train)
  })

  output$n_test <- renderText({
    if (is.null(split_data())) return("0")
    nrow(split_data()$test)
  })

  # Data preview
  output$data_preview <- renderDT({
    req(loaded_data())
    datatable(
      head(loaded_data()$data, 50),
      options = list(pageLength = 10, scrollX = TRUE, dom = 'tip'),
      rownames = FALSE,
      class = "compact"
    )
  })

  # Target distribution
  output$target_distribution <- renderPlotly({
    req(loaded_data())
    data <- loaded_data()$data
    target <- loaded_data()$target

    if (problem_type() == "classification") {
      counts <- data.frame(table(data[[target]]))
      names(counts) <- c("class", "count")

      plot_ly(counts, x = ~class, y = ~count, type = "bar",
              marker = list(color = "#6C5CE7"),
              hovertemplate = "%{x}<br>Count: %{y}<extra></extra>") %>%
        layout(
          xaxis = list(title = "Class"),
          yaxis = list(title = "Count"),
          plot_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    } else {
      plot_ly(x = data[[target]], type = "histogram", nbinsx = 30,
              marker = list(color = "#6C5CE7"),
              hovertemplate = "%{x:.1f}<br>Count: %{y}<extra></extra>") %>%
        layout(
          xaxis = list(title = target),
          yaxis = list(title = "Frequency"),
          plot_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    }
  })

  # Correlation plot
  output$correlation_plot <- renderPlotly({
    req(loaded_data())
    data <- loaded_data()$data
    features <- loaded_data()$features

    # Only numeric features
    numeric_data <- data[, features, drop = FALSE]
    numeric_data <- numeric_data[, sapply(numeric_data, is.numeric), drop = FALSE]

    if (ncol(numeric_data) < 2) {
      return(plot_ly() %>% layout(title = "Need at least 2 numeric features"))
    }

    cor_matrix <- cor(numeric_data, use = "pairwise.complete.obs")

    plot_ly(x = colnames(cor_matrix), y = rownames(cor_matrix), z = cor_matrix,
            type = "heatmap",
            colorscale = list(list(0, "#E74C3C"), list(0.5, "#FFFFFF"), list(1, "#00B894")),
            zmin = -1, zmax = 1,
            hovertemplate = "%{x} vs %{y}<br>r = %{z:.2f}<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "", autorange = "reversed")
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Train models
  observeEvent(input$train_models, {
    req(split_data(), input$models)

    train_data <- split_data()$train
    test_data <- split_data()$test
    target <- loaded_data()$target
    features <- loaded_data()$features
    ptype <- problem_type()

    models <- list()
    results <- list()

    showNotification("Training models...", type = "message", duration = 2)

    for (model_type in input$models) {
      tryCatch({
        if (model_type == "linear") {
          if (ptype == "regression") {
            m <- train_linear_regression(train_data, target, features)
          } else {
            m <- train_logistic_regression(train_data, target, features)
          }
        } else if (model_type == "tree" && HAS_RPART) {
          m <- train_decision_tree(train_data, target, features, input$tree_depth)
        } else if (model_type == "knn") {
          m <- train_knn(train_data, target, features, input$knn_k)
        } else {
          next
        }

        # Make predictions on test set
        predictions <- m$predict(test_data)
        actual <- test_data[[target]]

        # Calculate metrics
        if (ptype == "regression") {
          metrics <- regression_metrics(actual, predictions)
        } else {
          metrics <- classification_metrics(actual, predictions)
        }

        models[[m$name]] <- m
        results[[m$name]] <- list(
          metrics = metrics,
          predictions = predictions,
          actual = actual
        )

      }, error = function(e) {
        showNotification(paste("Error training", model_type, ":", e$message), type = "error")
      })
    }

    trained_models(models)
    model_results(results)

    # Update model selectors
    model_names <- names(models)
    updateSelectInput(session, "importance_model", choices = model_names, selected = model_names[1])
    updateSelectInput(session, "analysis_model", choices = model_names, selected = model_names[1])
    updateSelectInput(session, "predict_model", choices = model_names, selected = model_names[1])

    showNotification("Training complete!", type = "message")
  })

  # Clear results
  observeEvent(input$clear_results, {
    trained_models(list())
    model_results(list())
    updateSelectInput(session, "importance_model", choices = NULL)
    updateSelectInput(session, "analysis_model", choices = NULL)
    updateSelectInput(session, "predict_model", choices = NULL)
  })

  # Training status
  output$training_status <- renderUI({
    models <- trained_models()
    if (length(models) == 0) {
      div(class = "alert alert-info", "Select models and click 'Train Models' to begin.")
    } else {
      div(class = "alert alert-success",
          paste(length(models), "model(s) trained:", paste(names(models), collapse = ", ")))
    }
  })

  # Model comparison chart
  output$model_comparison <- renderPlotly({
    results <- model_results()

    if (length(results) == 0) {
      return(plot_ly() %>% layout(title = "No models trained yet"))
    }

    ptype <- problem_type()

    if (ptype == "regression") {
      metrics_df <- data.frame(
        model = names(results),
        RMSE = sapply(results, function(x) x$metrics$RMSE),
        MAE = sapply(results, function(x) x$metrics$MAE),
        R2 = sapply(results, function(x) x$metrics$R2),
        stringsAsFactors = FALSE
      )

      plot_ly(metrics_df, x = ~model, y = ~R2, type = "bar",
              name = "R²", marker = list(color = "#6C5CE7")) %>%
        layout(
          xaxis = list(title = ""),
          yaxis = list(title = "R² Score", range = c(0, 1)),
          plot_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)

    } else {
      metrics_df <- data.frame(
        model = names(results),
        Accuracy = sapply(results, function(x) x$metrics$Accuracy),
        Precision = sapply(results, function(x) x$metrics$Precision),
        Recall = sapply(results, function(x) x$metrics$Recall),
        F1 = sapply(results, function(x) x$metrics$F1_Score),
        stringsAsFactors = FALSE
      )

      metrics_long <- metrics_df %>%
        pivot_longer(-model, names_to = "metric", values_to = "value")

      plot_ly(metrics_long, x = ~model, y = ~value, color = ~metric,
              type = "bar",
              colors = c("#6C5CE7", "#00B894", "#FDCB6E", "#E17055")) %>%
        layout(
          barmode = "group",
          xaxis = list(title = ""),
          yaxis = list(title = "Score", range = c(0, 1)),
          legend = list(orientation = "h", y = -0.2),
          plot_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    }
  })

  # Metrics table
  output$metrics_table <- renderDT({
    results <- model_results()

    if (length(results) == 0) {
      return(datatable(data.frame(Message = "No models trained"), options = list(dom = 't')))
    }

    ptype <- problem_type()

    if (ptype == "regression") {
      metrics_df <- data.frame(
        Model = names(results),
        RMSE = sprintf("%.4f", sapply(results, function(x) x$metrics$RMSE)),
        MAE = sprintf("%.4f", sapply(results, function(x) x$metrics$MAE)),
        `R²` = sprintf("%.4f", sapply(results, function(x) x$metrics$R2)),
        `MAPE (%)` = sprintf("%.2f", sapply(results, function(x) x$metrics$MAPE)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    } else {
      metrics_df <- data.frame(
        Model = names(results),
        Accuracy = sprintf("%.4f", sapply(results, function(x) x$metrics$Accuracy)),
        Precision = sprintf("%.4f", sapply(results, function(x) x$metrics$Precision)),
        Recall = sprintf("%.4f", sapply(results, function(x) x$metrics$Recall)),
        `F1 Score` = sprintf("%.4f", sapply(results, function(x) x$metrics$F1_Score)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }

    datatable(metrics_df, options = list(dom = 't', ordering = TRUE),
              rownames = FALSE, class = "compact")
  })

  # Feature importance
  output$feature_importance <- renderPlotly({
    req(input$importance_model)
    models <- trained_models()

    if (length(models) == 0 || !input$importance_model %in% names(models)) {
      return(plot_ly() %>% layout(title = "Select a trained model"))
    }

    importance <- calculate_feature_importance(
      models[[input$importance_model]],
      loaded_data()$features
    )

    plot_ly(importance, x = ~reorder(feature, importance), y = ~importance,
            type = "bar", orientation = "h",
            marker = list(color = "#00B894"),
            hovertemplate = "%{y}<br>%{x:.1f}%<extra></extra>") %>%
      layout(
        xaxis = list(title = "Importance (%)"),
        yaxis = list(title = ""),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Confusion matrix / Residual plot title
  output$confusion_or_residual_title <- renderUI({
    if (problem_type() == "classification") {
      "Confusion Matrix"
    } else {
      "Residual Plot"
    }
  })

  # Confusion matrix / Residual plot
  output$confusion_or_residual <- renderPlotly({
    req(input$analysis_model)
    results <- model_results()

    if (length(results) == 0 || !input$analysis_model %in% names(results)) {
      return(plot_ly() %>% layout(title = "Select a trained model"))
    }

    result <- results[[input$analysis_model]]

    if (problem_type() == "classification") {
      cm <- result$metrics$confusion_matrix
      cm_df <- as.data.frame.table(cm)
      names(cm_df) <- c("Actual", "Predicted", "Count")

      plot_ly(cm_df, x = ~Predicted, y = ~Actual, z = ~Count, type = "heatmap",
              colorscale = list(list(0, "#FFFFFF"), list(1, "#6C5CE7")),
              hovertemplate = "Actual: %{y}<br>Predicted: %{x}<br>Count: %{z}<extra></extra>") %>%
        add_annotations(
          x = cm_df$Predicted, y = cm_df$Actual, text = cm_df$Count,
          showarrow = FALSE, font = list(color = "black", size = 14)
        ) %>%
        layout(
          xaxis = list(title = "Predicted"),
          yaxis = list(title = "Actual", autorange = "reversed")
        ) %>%
        config(displayModeBar = FALSE)

    } else {
      residuals <- result$actual - result$predictions

      plot_ly(x = result$predictions, y = residuals, type = "scatter", mode = "markers",
              marker = list(color = "#6C5CE7", opacity = 0.6),
              hovertemplate = "Predicted: %{x:.2f}<br>Residual: %{y:.2f}<extra></extra>") %>%
        add_hline(y = 0, line = list(dash = "dash", color = "red")) %>%
        layout(
          xaxis = list(title = "Predicted Values"),
          yaxis = list(title = "Residuals"),
          plot_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    }
  })

  # Actual vs Predicted
  output$actual_vs_predicted <- renderPlotly({
    results <- model_results()

    if (length(results) == 0) {
      return(plot_ly() %>% layout(title = "No models trained"))
    }

    # Use first model
    result <- results[[1]]

    if (problem_type() == "regression") {
      plot_ly(x = result$actual, y = result$predictions, type = "scatter", mode = "markers",
              marker = list(color = "#6C5CE7", opacity = 0.6),
              hovertemplate = "Actual: %{x:.2f}<br>Predicted: %{y:.2f}<extra></extra>") %>%
        add_trace(x = c(min(result$actual), max(result$actual)),
                  y = c(min(result$actual), max(result$actual)),
                  type = "scatter", mode = "lines",
                  line = list(dash = "dash", color = "red"),
                  name = "Perfect") %>%
        layout(
          xaxis = list(title = "Actual"),
          yaxis = list(title = "Predicted"),
          plot_bgcolor = "white",
          showlegend = FALSE
        ) %>%
        config(displayModeBar = FALSE)
    } else {
      # For classification, show accuracy by class
      accuracy_by_class <- tapply(
        as.character(result$actual) == as.character(result$predictions),
        result$actual,
        mean
      )

      plot_ly(x = names(accuracy_by_class), y = as.numeric(accuracy_by_class),
              type = "bar", marker = list(color = "#6C5CE7"),
              hovertemplate = "%{x}<br>Accuracy: %{y:.1%}<extra></extra>") %>%
        layout(
          xaxis = list(title = "Class"),
          yaxis = list(title = "Accuracy", tickformat = ".0%"),
          plot_bgcolor = "white"
        ) %>%
        config(displayModeBar = FALSE)
    }
  })

  # Prediction inputs
  output$prediction_inputs <- renderUI({
    req(loaded_data())
    features <- loaded_data()$features
    data <- loaded_data()$data

    input_list <- lapply(features, function(f) {
      if (is.numeric(data[[f]])) {
        numericInput(
          paste0("pred_", f),
          f,
          value = round(mean(data[[f]], na.rm = TRUE), 2),
          width = "200px"
        )
      } else {
        selectInput(
          paste0("pred_", f),
          f,
          choices = unique(data[[f]]),
          width = "200px"
        )
      }
    })

    do.call(tagList, input_list)
  })

  # Make prediction
  observeEvent(input$make_prediction, {
    req(input$predict_model, loaded_data())

    models <- trained_models()
    if (!input$predict_model %in% names(models)) {
      showNotification("Please train a model first", type = "warning")
      return()
    }

    model <- models[[input$predict_model]]
    features <- loaded_data()$features

    # Build input data frame
    new_data <- data.frame(
      lapply(features, function(f) {
        input[[paste0("pred_", f)]]
      })
    )
    names(new_data) <- features

    # Make prediction
    prediction <- model$predict(new_data)

    output$prediction_result <- renderUI({
      div(
        class = "alert alert-success",
        h5("Prediction Result"),
        tags$p(
          tags$strong("Model: "), input$predict_model, tags$br(),
          tags$strong("Prediction: "), as.character(prediction)
        )
      )
    })
  })
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
