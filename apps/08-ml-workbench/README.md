# Machine Learning Workbench

An interactive machine learning platform demonstrating the complete ML workflow from data preparation to model deployment.

## Features

### Data Setup
- Multiple built-in datasets (Iris, mtcars, airquality)
- Customizable feature selection
- Configurable train/test split ratios
- Reproducible results with seed control

### Model Training
- Multiple algorithm support:
  - Linear/Logistic Regression
  - Decision Trees (via rpart)
  - K-Nearest Neighbors
- Hyperparameter tuning
- Side-by-side model comparison

### Analysis
- Feature importance visualization
- Confusion matrix (classification)
- Residual analysis (regression)
- Actual vs Predicted plots

### Predictions
- Interactive prediction interface
- Real-time results
- Model selection

## Technical Highlights

### Custom ML Implementations

```r
# K-Nearest Neighbors from scratch
train_knn <- function(train_data, target, features, k = 5) {
  # Feature normalization
  means <- colMeans(train_features)
  sds <- apply(train_features, 2, sd)
  train_normalized <- scale(train_features, center = means, scale = sds)

  predict_fn <- function(newdata) {
    # Calculate Euclidean distances
    distances <- sqrt(rowSums((train_normalized - test_point)^2))
    # Majority vote or average for k nearest
    nearest_idx <- order(distances)[1:k]
    # ...
  }
}
```

### Evaluation Metrics

**Regression:**
- RMSE (Root Mean Square Error)
- MAE (Mean Absolute Error)
- R² (Coefficient of Determination)
- MAPE (Mean Absolute Percentage Error)

**Classification:**
- Accuracy
- Precision (macro-averaged)
- Recall (macro-averaged)
- F1 Score

## File Structure

```
08-ml-workbench/
├── app.R                  # Main application
├── R/
│   └── ml_functions.R     # ML algorithms and utilities
├── www/                   # Static assets
└── README.md
```

## Running the App

```r
shiny::runApp("apps/08-ml-workbench")
```

## Available Datasets

| Dataset | Type | Samples | Features | Target |
|---------|------|---------|----------|--------|
| Iris | Classification | 150 | 4 | Species (3 classes) |
| mtcars | Regression | 32 | 5 | MPG |
| airquality | Regression | 111 | 3 | Ozone |

## Workflow

1. **Data Setup**
   - Select dataset
   - Choose features
   - Set train/test ratio
   - Click "Prepare Data"

2. **Train Models**
   - Select algorithms
   - Configure hyperparameters
   - Click "Train Models"

3. **Analysis**
   - Compare model performance
   - Examine feature importance
   - Review error analysis

4. **Predict**
   - Select trained model
   - Enter feature values
   - Get predictions

## Dependencies

- Base R statistical functions
- Optional: `rpart` for Decision Trees

## Notes

- All algorithms implemented in base R (except Decision Trees)
- No external ML framework dependencies
- Suitable for educational purposes and demonstrations
