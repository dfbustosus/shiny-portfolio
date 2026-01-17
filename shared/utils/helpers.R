# Shared Utility Functions
# Common helpers used across multiple apps

# Format numbers with appropriate suffixes (K, M, B)
format_number <- function(x, digits = 1) {
  if (is.na(x) || !is.numeric(x)) return("N/A")

  abs_x <- abs(x)
  sign_x <- sign(x)

  if (abs_x >= 1e9) {
    result <- paste0(round(abs_x / 1e9, digits), "B")
  } else if (abs_x >= 1e6) {
    result <- paste0(round(abs_x / 1e6, digits), "M")
  } else if (abs_x >= 1e3) {
    result <- paste0(round(abs_x / 1e3, digits), "K")
  } else {
    result <- as.character(round(abs_x, digits))
  }

  if (sign_x < 0) paste0("-", result) else result
}

# Format currency
format_currency <- function(x, currency = "$", digits = 0) {
  if (is.na(x) || !is.numeric(x)) return("N/A")
  paste0(currency, format(round(x, digits), big.mark = ",", scientific = FALSE))
}

# Format percentage
format_percent <- function(x, digits = 1) {
  if (is.na(x) || !is.numeric(x)) return("N/A")
  paste0(round(x * 100, digits), "%")
}

# Calculate percentage change
pct_change <- function(new_val, old_val) {
  if (is.na(old_val) || old_val == 0) return(NA)
  (new_val - old_val) / old_val
}

# Create consistent date ranges for filtering
date_range_options <- function() {
  today <- Sys.Date()
  list(
    "Last 7 days" = c(today - 7, today),
    "Last 30 days" = c(today - 30, today),
    "Last 90 days" = c(today - 90, today),
    "Last year" = c(today - 365, today),
    "Year to date" = c(as.Date(paste0(format(today, "%Y"), "-01-01")), today)
  )
}

# Validate data frame has required columns
validate_columns <- function(df, required_cols) {
  missing <- setdiff(required_cols, names(df))
  if (length(missing) > 0) {
    stop(paste("Missing required columns:", paste(missing, collapse = ", ")))
  }
  invisible(TRUE)
}

# Safe division (avoids division by zero)
safe_divide <- function(numerator, denominator, default = 0) {
  ifelse(denominator == 0 | is.na(denominator), default, numerator / denominator)
}

# Generate color palette for charts
chart_colors <- function(n = 8) {
  colors <- c(
    "#2C3E50", "#18BC9C", "#3498DB", "#F39C12",
    "#E74C3C", "#9B59B6", "#1ABC9C", "#34495E"
  )
  if (n <= length(colors)) {
    colors[1:n]
  } else {
    colorRampPalette(colors)(n)
  }
}

# Create loading placeholder
loading_placeholder <- function(message = "Loading...") {
  div(
    class = "d-flex justify-content-center align-items-center",
    style = "min-height: 200px;",
    div(
      class = "text-center text-muted",
      tags$i(class = "fas fa-spinner fa-spin fa-2x mb-3"),
      tags$p(message)
    )
  )
}

# Notification helper
show_notification <- function(message, type = "message", duration = 3) {
  showNotification(
    message,
    type = type,
    duration = duration
  )
}
