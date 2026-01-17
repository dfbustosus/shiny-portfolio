# Portfolio Risk Analyzer

A comprehensive financial analytics tool demonstrating quantitative risk management, Monte Carlo simulation, and portfolio optimization techniques.

## Domain Expertise Demonstrated

This application showcases understanding of quantitative finance concepts:

- **Risk Metrics**: VaR, CVaR, Sharpe Ratio, Maximum Drawdown
- **Monte Carlo Simulation**: Forward-looking portfolio analysis
- **Correlation Analysis**: Asset dependency modeling
- **Portfolio Optimization**: Risk contribution analysis

## Features

### Portfolio Builder
- Interactive weight adjustment via sliders
- Real-time risk metric updates
- One-click equal weighting
- Sharpe ratio optimization
- Visual allocation display

### Risk Analysis
- Return distribution histogram with VaR overlay
- Rolling 20-day volatility tracking
- Correlation heatmap between assets
- Risk contribution breakdown by asset

### Monte Carlo Simulation
- Configurable number of simulations (100-2000)
- Adjustable forecast horizon (21-504 days)
- Confidence interval visualization (5-95%, 25-75%)
- Terminal value distribution analysis
- Probability of loss calculation

### Asset Analysis
- Individual asset performance comparison
- Comprehensive statistics table
- Daily returns comparison (boxplots)

## Technical Highlights

### Risk Metrics Implementation

```r
# Value at Risk
calculate_var <- function(returns, confidence = 0.95) {
  -quantile(returns, 1 - confidence, na.rm = TRUE)
}

# Conditional VaR (Expected Shortfall)
calculate_cvar <- function(returns, confidence = 0.95) {
  var_threshold <- quantile(returns, 1 - confidence)
  -mean(returns[returns <= var_threshold])
}

# Sharpe Ratio
calculate_sharpe <- function(returns, risk_free_rate = 0.02) {
  excess_return <- mean(returns) * 252 - risk_free_rate
  volatility <- sd(returns) * sqrt(252)
  excess_return / volatility
}
```

### Monte Carlo with Correlated Returns

```r
# Uses Cholesky decomposition for correlated random numbers
chol_matrix <- chol(cov_matrix)
z <- rnorm(n_assets)
daily_returns <- mean_returns + as.vector(t(chol_matrix) %*% z)
```

## File Structure

```
07-portfolio-analyzer/
├── app.R                  # Main application
├── R/
│   └── finance_utils.R    # Financial calculation functions
├── www/                   # Static assets
└── README.md
```

## Running the App

```r
shiny::runApp("apps/07-portfolio-analyzer")
```

## Simulated Assets

| Symbol | Description | Annual Return | Volatility |
|--------|-------------|---------------|------------|
| TECH | Technology sector | ~15% | ~25% |
| BANK | Financial sector | ~8% | ~20% |
| HEALTH | Healthcare sector | ~12% | ~18% |
| ENERGY | Energy sector | ~6% | ~30% |
| RETAIL | Consumer retail | ~10% | ~22% |

## Risk Metrics Definitions

| Metric | Description |
|--------|-------------|
| **VaR (95%)** | Maximum expected daily loss with 95% confidence |
| **CVaR** | Average loss when VaR is exceeded |
| **Sharpe Ratio** | Risk-adjusted return: (Return - Rf) / Volatility |
| **Max Drawdown** | Largest peak-to-trough decline |
| **Volatility** | Annualized standard deviation of returns |

## Use Cases

- Portfolio risk assessment
- Asset allocation optimization
- Scenario analysis and stress testing
- Investment committee presentations
- Client portfolio reporting
