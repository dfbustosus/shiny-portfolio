# Sales Analytics Dashboard

An enterprise-grade sales analytics dashboard demonstrating advanced Shiny development patterns.

## Features

- **KPI Cards**: Real-time metrics with period-over-period comparisons
- **Interactive Charts**: Revenue trends, regional distribution, category performance
- **Advanced Filtering**: Date range, region, category, and channel filters
- **Data Export**: Download filtered data as CSV
- **Responsive Design**: Works on desktop and tablet

## Technical Highlights

### Architecture
- **Shiny Modules**: Each component is encapsulated in its own module for reusability and maintainability
- **Reactive Programming**: Efficient use of `reactive()` and `reactiveValues()` for optimal performance
- **Separation of Concerns**: Clear separation between UI, server logic, and data processing

### Technologies
- `shiny` - Core framework
- `bslib` - Bootstrap 5 theming with Flatly theme
- `plotly` - Interactive visualizations
- `DT` - Interactive data tables
- `dplyr` - Data manipulation

## File Structure

```
01-sales-dashboard/
├── app.R                 # Main application
├── R/
│   ├── data_generator.R  # Synthetic data generation
│   ├── mod_kpi_cards.R   # KPI cards module
│   └── mod_charts.R      # Chart modules
├── www/                  # Static assets (if needed)
└── README.md
```

## Running the App

```r
# From the app directory
shiny::runApp()

# Or from parent directory
shiny::runApp("apps/01-sales-dashboard")
```

## Screenshots

The dashboard includes:
1. Filter bar with date range, region, category, and channel selectors
2. Four KPI cards showing revenue, orders, AOV, and units with trend indicators
3. Revenue trend line chart with daily/weekly/monthly aggregation
4. Regional distribution donut chart
5. Category performance bar chart
6. Top products horizontal bar chart
7. Sales channel comparison
8. Full data explorer with export capability
