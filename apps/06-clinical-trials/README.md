# Clinical Trial Dashboard

A comprehensive clinical trial monitoring dashboard demonstrating healthcare analytics, survival analysis, and regulatory-compliant data visualization.

## Domain Expertise Demonstrated

This application showcases deep understanding of pharmaceutical/clinical trial data analysis:

- **Survival Analysis**: Kaplan-Meier curves with treatment arm comparison
- **Efficacy Endpoints**: Response rates, change from baseline analysis
- **Safety Monitoring**: Adverse event tracking and classification
- **Laboratory Data**: Longitudinal biomarker trends
- **CDISC-like Structure**: Industry-standard data organization

## Features

### Enrollment Overview
- Cumulative enrollment tracking by treatment arm
- Site-level enrollment monitoring
- Patient demographics visualization

### Efficacy Analysis
- Interactive Kaplan-Meier survival curves
- Event rate comparison across treatment arms
- Week 12 response rate analysis
- Change from baseline boxplots

### Safety Monitoring
- Adverse event summary by type and severity
- Treatment-emergent AE comparison
- Cross-tabulation of AEs by treatment

### Laboratory Analysis
- Biomarker trends over time with confidence intervals
- Hemoglobin distribution by visit and treatment
- Complete lab data export

## Technical Highlights

### Survival Analysis Implementation
```r
# Custom Kaplan-Meier estimator
kaplan_meier <- function(time, event) {
  unique_times <- unique(time[event == 1])
  n_risk <- sapply(unique_times, function(t) sum(time >= t))
  n_event <- sapply(unique_times, function(t) sum(time == t & event == 1))
  survival <- cumprod(1 - n_event / n_risk)
  # Returns step function data for plotting
}
```

### Data Generation
- Realistic hazard ratios by treatment arm
- Correlated endpoints (response, survival, AEs)
- Proper censoring mechanisms
- CDISC-aligned variable naming

## File Structure

```
06-clinical-trials/
├── app.R                  # Main application
├── R/
│   └── data_generator.R   # Clinical data simulation
├── www/                   # Static assets
└── README.md
```

## Running the App

```r
shiny::runApp("apps/06-clinical-trials")
```

## Simulated Trial Design

| Parameter | Value |
|-----------|-------|
| Sample Size | 500 patients |
| Treatment Arms | Treatment A, Treatment B, Placebo |
| Randomization | 2:2:1 |
| Sites | 10 clinical sites |
| Follow-up | Up to 24 months |
| Primary Endpoint | Time to event |
| Key Secondary | Week 12 response |

## Compliance Considerations

The dashboard design follows principles suitable for:
- FDA submission packages
- Clinical study reports (CSR)
- Data monitoring committee (DMC) presentations
- Sponsor/CRO internal tracking
