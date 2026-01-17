# Machine Learning Functions
# Model training and evaluation using base R and standard packages

# Available datasets for ML
get_available_datasets <- function() {
  list(
    iris = list(
      name = "Iris (Classification)",
      type = "classification",
      loader = function() {
        data <- iris
        names(data) <- c("sepal_length", "sepal_width", "petal_length", "petal_width", "species")
        list(data = data, target = "species", features = names(data)[1:4])
      }
    ),
    mtcars = list(
      name = "Motor Trend Cars (Regression)",
      type = "regression",
      loader = function() {
        data <- mtcars
        data$car_name <- rownames(data)
        rownames(data) <- NULL
        list(data = data, target = "mpg", features = c("cyl", "disp", "hp", "wt", "qsec"))
      }
    ),
    airquality = list(
      name = "Air Quality (Regression)",
      type = "regression",
      loader = function() {
        data <- na.omit(airquality)
        list(data = data, target = "Ozone", features = c("Solar.R", "Wind", "Temp"))
      }
    )
  )
}

# Train-test split
train_test_split <- function(data, train_ratio = 0.7, seed = 42) {
  set.seed(seed)
  n <- nrow(data)
  train_idx <- sample(1:n, size = floor(train_ratio * n))
  list(
    train = data[train_idx, ],
    test = data[-train_idx, ]
  )
}

# Cross-validation folds
create_cv_folds <- function(n, k = 5, seed = 42) {
  set.seed(seed)
  folds <- sample(rep(1:k, length.out = n))
  lapply(1:k, function(i) which(folds == i))
}

# Linear Regression
train_linear_regression <- function(train_data, target, features) {
  formula <- as.formula(paste(target, "~", paste(features, collapse = " + ")))
  model <- lm(formula, data = train_data)

  list(
    model = model,
    type = "regression",
    name = "Linear Regression",
    predict = function(newdata) predict(model, newdata),
    coefficients = coef(model),
    summary = summary(model)
  )
}

# Logistic Regression (for classification)
train_logistic_regression <- function(train_data, target, features, reference_class = NULL) {
  formula <- as.formula(paste(target, "~", paste(features, collapse = " + ")))

  # For binary, use glm; for multiclass, use simple approach
  classes <- unique(train_data[[target]])

  if (length(classes) == 2) {
    model <- glm(formula, data = train_data, family = binomial())
    predict_fn <- function(newdata) {
      probs <- predict(model, newdata, type = "response")
      ifelse(probs > 0.5, classes[2], classes[1])
    }
  } else {
    # One-vs-all for multiclass
    models <- lapply(classes, function(cls) {
      train_data$binary_target <- as.integer(train_data[[target]] == cls)
      formula_binary <- as.formula(paste("binary_target ~", paste(features, collapse = " + ")))
      glm(formula_binary, data = train_data, family = binomial())
    })
    names(models) <- classes

    predict_fn <- function(newdata) {
      probs <- sapply(models, function(m) predict(m, newdata, type = "response"))
      classes[apply(probs, 1, which.max)]
    }
  }

  list(
    model = model,
    type = "classification",
    name = "Logistic Regression",
    predict = predict_fn,
    classes = classes
  )
}

# Decision Tree (simple implementation)
train_decision_tree <- function(train_data, target, features, max_depth = 5) {
  # Use rpart if available, otherwise simple split
  if (requireNamespace("rpart", quietly = TRUE)) {
    formula <- as.formula(paste(target, "~", paste(features, collapse = " + ")))

    is_classification <- is.factor(train_data[[target]]) || is.character(train_data[[target]])
    method <- if (is_classification) "class" else "anova"

    model <- rpart::rpart(formula, data = train_data, method = method,
                          control = rpart::rpart.control(maxdepth = max_depth, cp = 0.01))

    predict_fn <- function(newdata) {
      if (is_classification) {
        predict(model, newdata, type = "class")
      } else {
        predict(model, newdata)
      }
    }

    list(
      model = model,
      type = if (is_classification) "classification" else "regression",
      name = "Decision Tree",
      predict = predict_fn,
      tree = model
    )
  } else {
    # Fallback: use linear model
    train_linear_regression(train_data, target, features)
  }
}

# K-Nearest Neighbors
train_knn <- function(train_data, target, features, k = 5) {
  train_features <- as.matrix(train_data[, features])
  train_labels <- train_data[[target]]

  is_classification <- is.factor(train_labels) || is.character(train_labels)

  # Normalize features
  means <- colMeans(train_features)
  sds <- apply(train_features, 2, sd)
  sds[sds == 0] <- 1  # Avoid division by zero

  train_normalized <- scale(train_features, center = means, scale = sds)

  predict_fn <- function(newdata) {
    test_features <- as.matrix(newdata[, features])
    test_normalized <- scale(test_features, center = means, scale = sds)

    predictions <- sapply(1:nrow(test_normalized), function(i) {
      # Calculate distances
      distances <- sqrt(rowSums((train_normalized - matrix(test_normalized[i, ],
                                                           nrow = nrow(train_normalized),
                                                           ncol = ncol(train_normalized),
                                                           byrow = TRUE))^2))

      # Get k nearest neighbors
      nearest_idx <- order(distances)[1:min(k, length(distances))]
      nearest_labels <- train_labels[nearest_idx]

      if (is_classification) {
        # Majority vote
        names(sort(table(nearest_labels), decreasing = TRUE))[1]
      } else {
        # Average
        mean(as.numeric(nearest_labels))
      }
    })

    if (is_classification) {
      factor(predictions, levels = levels(as.factor(train_labels)))
    } else {
      as.numeric(predictions)
    }
  }

  list(
    model = list(train_features = train_normalized, train_labels = train_labels, k = k),
    type = if (is_classification) "classification" else "regression",
    name = paste0("KNN (k=", k, ")"),
    predict = predict_fn
  )
}

# Evaluation metrics for regression
regression_metrics <- function(actual, predicted) {
  residuals <- actual - predicted
  ss_res <- sum(residuals^2)
  ss_tot <- sum((actual - mean(actual))^2)

  list(
    RMSE = sqrt(mean(residuals^2)),
    MAE = mean(abs(residuals)),
    R2 = 1 - (ss_res / ss_tot),
    MAPE = mean(abs(residuals / actual)) * 100
  )
}

# Evaluation metrics for classification
classification_metrics <- function(actual, predicted) {
  actual <- as.factor(actual)
  predicted <- as.factor(predicted)

  # Ensure same levels
  all_levels <- union(levels(actual), levels(predicted))
  actual <- factor(actual, levels = all_levels)
  predicted <- factor(predicted, levels = all_levels)

  confusion <- table(Actual = actual, Predicted = predicted)

  accuracy <- sum(diag(confusion)) / sum(confusion)

  # Per-class metrics
  n_classes <- length(all_levels)

  if (n_classes == 2) {
    tp <- confusion[2, 2]
    tn <- confusion[1, 1]
    fp <- confusion[1, 2]
    fn <- confusion[2, 1]

    precision <- if ((tp + fp) > 0) tp / (tp + fp) else 0
    recall <- if ((tp + fn) > 0) tp / (tp + fn) else 0
    f1 <- if ((precision + recall) > 0) 2 * precision * recall / (precision + recall) else 0
  } else {
    # Macro average for multiclass
    precisions <- sapply(1:n_classes, function(i) {
      tp <- confusion[i, i]
      fp <- sum(confusion[, i]) - tp
      if ((tp + fp) > 0) tp / (tp + fp) else 0
    })

    recalls <- sapply(1:n_classes, function(i) {
      tp <- confusion[i, i]
      fn <- sum(confusion[i, ]) - tp
      if ((tp + fn) > 0) tp / (tp + fn) else 0
    })

    precision <- mean(precisions)
    recall <- mean(recalls)
    f1 <- if ((precision + recall) > 0) 2 * precision * recall / (precision + recall) else 0
  }

  list(
    Accuracy = accuracy,
    Precision = precision,
    Recall = recall,
    F1_Score = f1,
    confusion_matrix = confusion
  )
}

# Feature importance (for linear models)
calculate_feature_importance <- function(model, features) {
  if ("lm" %in% class(model$model)) {
    coefs <- abs(coef(model$model)[-1])  # Exclude intercept
    importance <- coefs / sum(coefs) * 100
    data.frame(
      feature = names(importance),
      importance = as.numeric(importance),
      stringsAsFactors = FALSE
    )
  } else if ("rpart" %in% class(model$model)) {
    imp <- model$model$variable.importance
    if (is.null(imp)) {
      data.frame(feature = features, importance = rep(100/length(features), length(features)))
    } else {
      data.frame(
        feature = names(imp),
        importance = as.numeric(imp) / sum(imp) * 100,
        stringsAsFactors = FALSE
      )
    }
  } else {
    data.frame(feature = features, importance = rep(100/length(features), length(features)))
  }
}
