# Sales Data Generator
# Generates realistic synthetic sales data for the dashboard

generate_sales_data <- function(n_records = 5000, seed = 42) {
  set.seed(seed)

  # Date range: last 2 years

  end_date <- Sys.Date()
  start_date <- end_date - 730

  # Products and categories
  products <- data.frame(
    product_id = 1:20,
    product_name = c(
      "Laptop Pro", "Desktop Elite", "Monitor 27\"", "Monitor 32\"",
      "Keyboard Wireless", "Mouse Ergonomic", "Webcam HD", "Headset Pro",
      "USB Hub", "Docking Station", "Laptop Stand", "Cable Kit",
      "External SSD 1TB", "External SSD 2TB", "RAM 16GB", "RAM 32GB",
      "Graphics Card", "Processor i7", "Motherboard", "Power Supply"
    ),
    category = c(
      rep("Computers", 2), rep("Displays", 2), rep("Peripherals", 4),
      rep("Accessories", 4), rep("Storage", 2), rep("Memory", 2),
      rep("Components", 4)
    ),
    base_price = c(
      1299, 1599, 349, 549, 79, 59, 129, 199,
      49, 299, 89, 29, 149, 249, 89, 169,
      599, 399, 249, 129
    ),
    stringsAsFactors = FALSE
  )

  # Regions
  regions <- c("North America", "Europe", "Asia Pacific", "Latin America")
  region_weights <- c(0.4, 0.3, 0.2, 0.1)

  # Sales channels
  channels <- c("Online", "Retail", "Enterprise", "Partner")
  channel_weights <- c(0.45, 0.25, 0.20, 0.10)

  # Generate records
  dates <- sample(seq(start_date, end_date, by = "day"), n_records, replace = TRUE)

  # Add seasonality - more sales in Q4 (holiday season)
  month_weights <- c(0.7, 0.7, 0.8, 0.85, 0.9, 0.85, 0.8, 0.9, 0.95, 1.0, 1.1, 1.3)

  sales_data <- data.frame(
    order_id = paste0("ORD-", sprintf("%06d", 1:n_records)),
    order_date = dates,
    product_id = sample(1:20, n_records, replace = TRUE),
    region = sample(regions, n_records, replace = TRUE, prob = region_weights),
    channel = sample(channels, n_records, replace = TRUE, prob = channel_weights),
    quantity = sample(1:5, n_records, replace = TRUE, prob = c(0.5, 0.25, 0.15, 0.07, 0.03)),
    stringsAsFactors = FALSE
  )

  # Merge with products
  sales_data <- merge(sales_data, products, by = "product_id")

  # Calculate prices with some variation
  sales_data$unit_price <- sales_data$base_price * runif(nrow(sales_data), 0.9, 1.1)
  sales_data$unit_price <- round(sales_data$unit_price, 2)

  # Apply discount for larger quantities
  sales_data$discount <- ifelse(
    sales_data$quantity >= 3, runif(nrow(sales_data), 0.05, 0.15), 0
  )
  sales_data$discount <- round(sales_data$discount, 2)

  # Calculate totals
  sales_data$subtotal <- sales_data$unit_price * sales_data$quantity
  sales_data$discount_amount <- sales_data$subtotal * sales_data$discount
  sales_data$total <- sales_data$subtotal - sales_data$discount_amount
  sales_data$total <- round(sales_data$total, 2)

  # Add derived date columns
  sales_data$year <- as.integer(format(sales_data$order_date, "%Y"))
  sales_data$month <- as.integer(format(sales_data$order_date, "%m"))
  sales_data$month_name <- format(sales_data$order_date, "%B")
  sales_data$quarter <- paste0("Q", ceiling(sales_data$month / 3))
  sales_data$day_of_week <- weekdays(sales_data$order_date)
  sales_data$week <- as.integer(format(sales_data$order_date, "%V"))

  # Order columns
  sales_data <- sales_data[, c(
    "order_id", "order_date", "year", "month", "month_name", "quarter",
    "day_of_week", "week", "product_id", "product_name", "category",
    "region", "channel", "quantity", "unit_price", "subtotal",
    "discount", "discount_amount", "total"
  )]

  # Sort by date
  sales_data <- sales_data[order(sales_data$order_date), ]
  rownames(sales_data) <- NULL

  return(sales_data)
}

# Function to get summary statistics
get_sales_summary <- function(data) {
  list(
    total_revenue = sum(data$total, na.rm = TRUE),
    total_orders = nrow(data),
    avg_order_value = mean(data$total, na.rm = TRUE),
    total_units = sum(data$quantity, na.rm = TRUE),
    unique_products = length(unique(data$product_id)),
    date_range = c(min(data$order_date), max(data$order_date))
  )
}
