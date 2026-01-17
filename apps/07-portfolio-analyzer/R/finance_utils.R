# Finance Utilities
# Functions for portfolio analysis and risk calculations

# Generate synthetic stock price data
generate_stock_data <- function(symbols = c("TECH", "BANK", "HEALTH", "ENERGY", "RETAIL"),
                                 n_days = 252 * 3, seed = 42) {
  set.seed(seed)

  end_date <- Sys.Date()
  dates <- seq(end_date - n_days + 1, end_date, by = "day")
  # Filter to business days (approximate - exclude weekends)
  dates <- dates[!weekdays(dates) %in% c("Saturday", "Sunday")]

  # Stock parameters (annual return, volatility)
  params <- list(
    TECH = list(mu = 0.15, sigma = 0.25, price = 150),
    BANK = list(mu = 0.08, sigma = 0.20, price = 45),
    HEALTH = list(mu = 0.12, sigma = 0.18, price = 280),
    ENERGY = list(mu = 0.06, sigma = 0.30, price = 75),
    RETAIL = list(mu = 0.10, sigma = 0.22, price = 120)
  )

  # Generate prices using geometric Brownian motion
  prices <- lapply(symbols, function(sym) {
    p <- params[[sym]]
    daily_mu <- p$mu / 252
    daily_sigma <- p$sigma / sqrt(252)

    # Generate daily returns
    returns <- rnorm(length(dates), mean = daily_mu, sd = daily_sigma)

    # Calculate prices
    price_path <- p$price * cumprod(1 + returns)

    data.frame(
      date = dates,
      symbol = sym,
      price = round(price_path, 2),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, prices)
}

# Calculate daily returns
calculate_returns <- function(prices_df) {
  prices_wide <- tidyr::pivot_wider(prices_df, names_from = symbol, values_from = price)

  returns_df <- prices_wide
  for (col in names(returns_df)[-1]) {
    returns_df[[col]] <- c(NA, diff(log(prices_wide[[col]])))
  }

  returns_df <- returns_df[-1, ]  # Remove first row (NA)
  returns_df
}

# Portfolio return calculation
portfolio_return <- function(returns_matrix, weights) {
  as.vector(returns_matrix %*% weights)
}

# Calculate Value at Risk (VaR)
calculate_var <- function(returns, confidence = 0.95) {
  -quantile(returns, 1 - confidence, na.rm = TRUE)
}

# Calculate Conditional VaR (Expected Shortfall)
calculate_cvar <- function(returns, confidence = 0.95) {
  var_threshold <- quantile(returns, 1 - confidence, na.rm = TRUE)
  -mean(returns[returns <= var_threshold], na.rm = TRUE)
}

# Calculate Sharpe Ratio
calculate_sharpe <- function(returns, risk_free_rate = 0.02) {
  excess_return <- mean(returns, na.rm = TRUE) * 252 - risk_free_rate
  volatility <- sd(returns, na.rm = TRUE) * sqrt(252)
  if (volatility == 0) return(NA)
  excess_return / volatility
}

# Calculate Maximum Drawdown
calculate_max_drawdown <- function(returns) {
  cum_returns <- cumprod(1 + returns)
  rolling_max <- cummax(cum_returns)
  drawdown <- (cum_returns - rolling_max) / rolling_max
  min(drawdown, na.rm = TRUE)
}

# Monte Carlo simulation for portfolio
monte_carlo_simulation <- function(returns_matrix, weights, n_simulations = 1000,
                                    n_days = 252, seed = 42) {
  set.seed(seed)

  # Calculate expected returns and covariance
  mean_returns <- colMeans(returns_matrix, na.rm = TRUE)
  cov_matrix <- cov(returns_matrix, use = "pairwise.complete.obs")

  # Cholesky decomposition for correlated random numbers
  chol_matrix <- chol(cov_matrix)

  # Simulate paths
  simulations <- matrix(NA, nrow = n_simulations, ncol = n_days + 1)
  simulations[, 1] <- 1  # Start at 1 (normalized)

  for (sim in 1:n_simulations) {
    for (day in 2:(n_days + 1)) {
      # Generate correlated random returns
      z <- rnorm(length(weights))
      daily_returns <- mean_returns + as.vector(t(chol_matrix) %*% z)

      # Portfolio return
      port_return <- sum(daily_returns * weights)
      simulations[sim, day] <- simulations[sim, day - 1] * (1 + port_return)
    }
  }

  simulations
}

# Calculate correlation matrix
calculate_correlation <- function(returns_matrix) {
  cor(returns_matrix, use = "pairwise.complete.obs")
}

# Portfolio optimization (simple mean-variance)
optimize_portfolio <- function(returns_matrix, target_return = NULL, min_weight = 0, max_weight = 1) {
  n_assets <- ncol(returns_matrix)
  mean_returns <- colMeans(returns_matrix, na.rm = TRUE)
  cov_matrix <- cov(returns_matrix, use = "pairwise.complete.obs")

  # Simple optimization: minimize variance for different target returns
  target_returns <- seq(min(mean_returns), max(mean_returns), length.out = 50)

  efficient_frontier <- lapply(target_returns, function(target) {
    # Simplified: use equal weight as base and adjust
    weights <- rep(1/n_assets, n_assets)

    # Adjust weights towards highest returning assets for higher targets
    if (!is.null(target)) {
      weight_adj <- (mean_returns - mean(mean_returns)) * (target / max(abs(mean_returns)))
      weights <- weights + weight_adj * 0.5
      weights <- pmax(min_weight, pmin(max_weight, weights))
      weights <- weights / sum(weights)
    }

    port_return <- sum(weights * mean_returns) * 252
    port_vol <- sqrt(t(weights) %*% cov_matrix %*% weights) * sqrt(252)
    sharpe <- (port_return - 0.02) / port_vol

    list(
      weights = weights,
      return = port_return,
      volatility = as.numeric(port_vol),
      sharpe = as.numeric(sharpe)
    )
  })

  efficient_frontier
}

# Calculate rolling metrics
calculate_rolling_metrics <- function(returns, window = 20) {
  n <- length(returns)
  if (n < window) return(NULL)

  rolling_vol <- sapply((window):n, function(i) {
    sd(returns[(i - window + 1):i], na.rm = TRUE) * sqrt(252)
  })

  rolling_sharpe <- sapply((window):n, function(i) {
    r <- returns[(i - window + 1):i]
    calculate_sharpe(r)
  })

  data.frame(
    index = (window):n,
    volatility = rolling_vol,
    sharpe = rolling_sharpe
  )
}
