# Data Simulator
# Generates realistic simulated metrics for real-time monitoring

# Simulate server metrics (CPU, Memory, Network, Disk)
simulate_server_metrics <- function(previous = NULL) {

  current_time <- Sys.time()

  if (is.null(previous)) {
    # Initialize with baseline values
    cpu <- runif(1, 20, 40)
    memory <- runif(1, 40, 60)
    network_in <- runif(1, 100, 500)
    network_out <- runif(1, 50, 300)
    disk_read <- runif(1, 10, 50)
    disk_write <- runif(1, 5, 30)
    requests <- round(runif(1, 50, 200))
    errors <- round(runif(1, 0, 5))
    latency <- runif(1, 10, 50)
  } else {
    # Generate values that follow previous with some variation
    # CPU: tends to have spikes
    cpu <- previous$cpu + rnorm(1, 0, 5)
    if (runif(1) > 0.95) cpu <- cpu + runif(1, 20, 40)  # Random spike
    cpu <- max(5, min(100, cpu))

    # Memory: slow changes
    memory <- previous$memory + rnorm(1, 0, 2)
    memory <- max(20, min(95, memory))

    # Network: bursty traffic
    network_in <- previous$network_in * runif(1, 0.8, 1.2) + rnorm(1, 0, 50)
    network_in <- max(10, min(2000, network_in))

    network_out <- previous$network_out * runif(1, 0.8, 1.2) + rnorm(1, 0, 30)
    network_out <- max(5, min(1500, network_out))

    # Disk I/O
    disk_read <- previous$disk_read * runif(1, 0.7, 1.3)
    disk_read <- max(1, min(200, disk_read))

    disk_write <- previous$disk_write * runif(1, 0.7, 1.3)
    disk_write <- max(1, min(150, disk_write))

    # Requests: varies with time of day simulation
    base_requests <- 100 + 50 * sin(as.numeric(current_time) / 60)
    requests <- round(base_requests + rnorm(1, 0, 20))
    requests <- max(10, requests)

    # Errors: correlated with load
    error_rate <- 0.02 + 0.03 * (cpu / 100)
    errors <- round(requests * error_rate * runif(1, 0.5, 1.5))
    errors <- max(0, errors)

    # Latency: increases with load
    latency <- 20 + (cpu * 0.5) + rnorm(1, 0, 10)
    latency <- max(5, min(500, latency))
  }

  list(
    timestamp = current_time,
    cpu = round(cpu, 1),
    memory = round(memory, 1),
    network_in = round(network_in, 1),
    network_out = round(network_out, 1),
    disk_read = round(disk_read, 1),
    disk_write = round(disk_write, 1),
    requests = requests,
    errors = errors,
    latency = round(latency, 1)
  )
}

# Simulate stock price data
simulate_stock_data <- function(previous = NULL, symbols = c("TECH", "FIN", "HEALTH", "ENERGY")) {

  current_time <- Sys.time()

  if (is.null(previous)) {
    prices <- c(150.00, 45.50, 280.00, 75.25)
    names(prices) <- symbols
    volumes <- c(1000000, 500000, 750000, 300000)
    names(volumes) <- symbols
  } else {
    prices <- sapply(symbols, function(s) {
      prev_price <- previous$prices[s]
      change <- rnorm(1, 0, prev_price * 0.002)  # 0.2% volatility
      max(1, prev_price + change)
    })

    volumes <- sapply(symbols, function(s) {
      prev_vol <- previous$volumes[s]
      new_vol <- prev_vol * runif(1, 0.9, 1.1) + rnorm(1, 0, 10000)
      max(10000, round(new_vol))
    })
  }

  list(
    timestamp = current_time,
    prices = round(prices, 2),
    volumes = volumes,
    changes = if (is.null(previous)) {
      setNames(rep(0, length(symbols)), symbols)
    } else {
      round((prices - previous$prices) / previous$prices * 100, 2)
    }
  )
}

# Simulate IoT sensor data
simulate_sensor_data <- function(previous = NULL, n_sensors = 5) {

  current_time <- Sys.time()
  sensor_ids <- paste0("Sensor_", 1:n_sensors)

  if (is.null(previous)) {
    temps <- runif(n_sensors, 20, 30)
    humidity <- runif(n_sensors, 40, 60)
    pressure <- runif(n_sensors, 1010, 1020)
    status <- rep("OK", n_sensors)
  } else {
    temps <- sapply(1:n_sensors, function(i) {
      prev <- previous$temperature[i]
      new_val <- prev + rnorm(1, 0, 0.5)
      max(10, min(45, new_val))
    })

    humidity <- sapply(1:n_sensors, function(i) {
      prev <- previous$humidity[i]
      new_val <- prev + rnorm(1, 0, 1)
      max(20, min(90, new_val))
    })

    pressure <- sapply(1:n_sensors, function(i) {
      prev <- previous$pressure[i]
      new_val <- prev + rnorm(1, 0, 0.5)
      max(990, min(1040, new_val))
    })

    # Random sensor failures (rare)
    status <- sapply(temps, function(t) {
      if (runif(1) > 0.98) "WARNING"
      else if (t > 40 || t < 15) "ALERT"
      else "OK"
    })
  }

  list(
    timestamp = current_time,
    sensor_id = sensor_ids,
    temperature = round(temps, 1),
    humidity = round(humidity, 1),
    pressure = round(pressure, 1),
    status = status
  )
}

# Create time series from history
create_time_series <- function(history, metric) {
  if (length(history) == 0) return(NULL)

  data.frame(
    timestamp = sapply(history, function(x) as.character(x$timestamp)),
    value = sapply(history, function(x) x[[metric]]),
    stringsAsFactors = FALSE
  )
}
