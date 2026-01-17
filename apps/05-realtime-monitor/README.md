# Real-time Simulation Dashboard

A server monitoring dashboard demonstrating real-time data visualization and reactive programming patterns.

## Features

- **Live Metrics**:
  - CPU usage with threshold alerts
  - Memory consumption tracking
  - Network I/O (inbound/outbound)
  - Disk read/write operations
  - Request counts and error rates
  - Response latency monitoring

- **Interactive Controls**:
  - Start/stop monitoring
  - Configurable update interval (500ms - 5s)
  - Data reset functionality

- **Visualizations**:
  - Real-time time series charts
  - Gauge indicators with thresholds
  - Alert system with severity levels

- **System Health Page**:
  - Active alerts panel
  - Resource utilization gauges
  - Historical summary statistics

## Technical Highlights

### Real-time Patterns

```r
# Periodic refresh with invalidateLater
observe({
  if (is_running()) {
    invalidateLater(input$update_interval)
    # Generate new data...
  }
})

# State management with reactiveVal
current_data <- reactiveVal(NULL)
history <- reactiveVal(list())

# Prevent cascading updates with isolate
prev <- isolate(current_data())
```

### Architecture
- **Data Simulation**: Realistic metric generation with trends and spikes
- **History Management**: Rolling window of last 100 data points
- **Alert System**: Threshold-based warnings and critical alerts
- **Performance**: Efficient reactive chains to minimize re-computation

### Technologies
- `shiny` - Reactive framework
- `bslib` - Bootstrap 5 theming
- `plotly` - Real-time interactive charts
- `invalidateLater` - Timer-based reactivity

## File Structure

```
05-realtime-monitor/
├── app.R                  # Main application
├── R/
│   └── data_simulator.R   # Metric simulation functions
├── www/                   # Static assets
└── README.md
```

## Running the App

```r
# From the app directory
shiny::runApp()

# Or from parent directory
shiny::runApp("apps/05-realtime-monitor")
```

## Alert Thresholds

| Metric | Warning | Critical |
|--------|---------|----------|
| CPU | 70% | 90% |
| Memory | 80% | 95% |
| Latency | 100ms | 200ms |

## Simulated Metrics

The simulator generates realistic data patterns:

- **CPU**: Normal range 20-40%, with occasional spikes
- **Memory**: Slow drift with bounded range
- **Network**: Bursty traffic patterns
- **Disk I/O**: Variable load
- **Requests**: Time-of-day variation
- **Errors**: Correlated with CPU load
- **Latency**: Increases with system load

## Performance Considerations

- Maximum history of 100 data points to limit memory
- Charts optimized with `displayModeBar = FALSE`
- Efficient reactive chains using `isolate()`
- Configurable update intervals for system load management
