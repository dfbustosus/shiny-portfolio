# Interactive Data Explorer

A flexible data exploration tool for analyzing datasets through summary statistics and dynamic visualizations.

## Features

- **Multiple Data Sources**: Upload CSV files or select from built-in sample datasets
- **Automatic Type Detection**: Identifies numeric, categorical, date, and other column types
- **Comprehensive Statistics**:
  - Column overview with type and missing value analysis
  - Numeric column statistics (min, max, mean, median, quartiles, SD)
  - Categorical column analysis (unique values, most common)
- **7 Visualization Types**:
  - Histogram
  - Scatter Plot
  - Box Plot
  - Bar Chart
  - Line Chart
  - Density Plot
  - Correlation Heatmap
- **Data Filtering**: Filter by numeric ranges or categorical values
- **Export Options**: Download filtered data as CSV or RDS

## Technical Highlights

### Architecture
- **Modular Design**: Separate modules for data upload, statistics, and visualization
- **Dynamic UI**: UI elements update based on data characteristics
- **Error Handling**: Graceful handling of edge cases and invalid inputs

### Technologies
- `shiny` - Core framework
- `bslib` - Bootstrap 5 theming
- `plotly` - Interactive visualizations
- `DT` - Interactive data tables
- `ggplot2` - Used for density calculations

## File Structure

```
02-data-explorer/
├── app.R                    # Main application
├── R/
│   ├── mod_data_upload.R    # File upload and sample data module
│   ├── mod_statistics.R     # Summary statistics module
│   └── mod_visualization.R  # Dynamic visualization module
├── www/                     # Static assets
└── README.md
```

## Running the App

```r
# From the app directory
shiny::runApp()

# Or from parent directory
shiny::runApp("apps/02-data-explorer")
```

## Sample Datasets Included

1. **Motor Trend Cars (mtcars)** - Fuel consumption and automobile design attributes
2. **Iris Flowers** - Measurements of 150 iris flowers from 3 species
3. **Air Quality** - Daily air quality measurements in New York
4. **Diamonds** - Prices and attributes of diamonds (requires ggplot2)

## Usage Tips

- Start with a sample dataset to explore the features
- Use the correlation heatmap to identify relationships between numeric variables
- Box plots are great for comparing distributions across categories
- The scatter plot supports color coding by categorical variables
