# Package Dependencies for Shiny Portfolio
# Run this script to install all required packages

required_packages <- c(

  # Core Shiny
  "shiny",
  "bslib",
  "bsicons",
  "htmltools",
  "shinyjs",

  # Data manipulation
  "dplyr",
  "tidyr",
  "lubridate",
  "stringr",

  # Visualization
  "ggplot2",
  "plotly",
  "scales",

  # Tables
  "DT",

  # Maps
  "leaflet",

  # Database
  "DBI",
  "RSQLite",

  # Machine Learning (optional but recommended)
  "rpart",

  # Utilities
  "jsonlite",
  "readr"
)

# Function to install missing packages
install_if_missing <- function(packages) {
  missing <- packages[!(packages %in% installed.packages()[, "Package"])]
  if (length(missing) > 0) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    install.packages(missing, dependencies = TRUE)
  } else {
    message("All required packages are already installed.")
  }
}

# Run installation
install_if_missing(required_packages)

message("\nAll dependencies installed successfully!")
message("You can now run any of the apps in the /apps directory.")
message("\n=== Available Applications ===")
message("01-sales-dashboard     - Executive sales analytics")
message("02-data-explorer       - Interactive data exploration")
message("03-geospatial-viz      - Mapping with Leaflet")
message("04-task-manager        - CRUD with SQLite")
message("05-realtime-monitor    - Live data streaming")
message("06-clinical-trials     - Healthcare analytics")
message("07-portfolio-analyzer  - Financial risk analysis")
message("08-ml-workbench        - Machine learning workflow")
