# R Shiny Portfolio

[![R](https://img.shields.io/badge/R-%3E%3D4.0-276DC3?style=flat&logo=r&logoColor=white)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/Shiny-1.8+-13B5EA?style=flat&logo=rstudio&logoColor=white)](https://shiny.rstudio.com/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Applications](https://img.shields.io/badge/Applications-8-success)](./apps)
[![Code Style](https://img.shields.io/badge/Code%20Style-tidyverse-blue)](https://style.tidyverse.org/)

A comprehensive portfolio of **8 production-grade R Shiny applications** demonstrating advanced development patterns, domain expertise across multiple industries, and modern UI/UX design principles.

---

## 🎯 Executive Summary

This repository showcases **enterprise-level Shiny development skills** through diverse applications spanning:

| Domain | Application | Business Value |
|--------|-------------|----------------|
| **Business Intelligence** | Sales Analytics Dashboard | Executive KPI tracking, revenue analysis |
| **Data Science** | Interactive Data Explorer | Ad-hoc data analysis, EDA automation |
| **Geospatial** | Location Intelligence | Spatial data visualization, mapping |
| **Operations** | Task Management System | CRUD operations, database integration |
| **DevOps** | Real-time Monitoring | Live metrics, alerting systems |
| **Healthcare** | Clinical Trial Dashboard | Survival analysis, regulatory reporting |
| **Finance** | Portfolio Risk Analyzer | Risk metrics, Monte Carlo simulation |
| **Machine Learning** | ML Workbench | Model training, evaluation, deployment |

---

## 📊 Applications Overview

### Core Business Applications

| # | Application | Key Features | Technologies |
|---|-------------|--------------|--------------|
| 01 | [Sales Dashboard](./apps/01-sales-dashboard) | KPIs, trends, regional analysis | plotly, bslib, modules |
| 02 | [Data Explorer](./apps/02-data-explorer) | File upload, 7 chart types, export | DT, dynamic UI |
| 03 | [Geospatial Viz](./apps/03-geospatial-viz) | Maps, clustering, multiple datasets | leaflet, spatial |
| 04 | [Task Manager](./apps/04-task-manager) | Full CRUD, SQLite backend | DBI, RSQLite |
| 05 | [Real-time Monitor](./apps/05-realtime-monitor) | Live streaming, alerts, gauges | invalidateLater |

### Domain-Specific Applications

| # | Application | Domain | Key Features |
|---|-------------|--------|--------------|
| 06 | [Clinical Trials](./apps/06-clinical-trials) | Healthcare/Pharma | Kaplan-Meier curves, AE tracking, CDISC structure |
| 07 | [Portfolio Analyzer](./apps/07-portfolio-analyzer) | Finance | VaR, Monte Carlo, Sharpe ratio, risk contribution |
| 08 | [ML Workbench](./apps/08-ml-workbench) | Data Science | Model comparison, cross-validation, predictions |

---

## 🚀 Quick Start

### Prerequisites

- **R** >= 4.0.0
- **RStudio** (recommended) or any R IDE

### Installation

```bash
# Clone the repository
git clone https://github.com/yourusername/shiny-portfolio.git
cd shiny-portfolio

# Install all dependencies
Rscript DEPENDENCIES.R
```

### Running Applications

```r
# Run any application from the project root
shiny::runApp("apps/01-sales-dashboard")
shiny::runApp("apps/02-data-explorer")
shiny::runApp("apps/03-geospatial-viz")
shiny::runApp("apps/04-task-manager")
shiny::runApp("apps/05-realtime-monitor")
shiny::runApp("apps/06-clinical-trials")
shiny::runApp("apps/07-portfolio-analyzer")
shiny::runApp("apps/08-ml-workbench")
```

---

## 🏗️ Architecture & Design Patterns

### Modular Architecture

Each application follows **separation of concerns** principles:

```
app-name/
├── app.R              # Main entry point
├── R/
│   ├── mod_*.R        # Shiny modules
│   ├── data_*.R       # Data processing
│   └── utils.R        # Helper functions
├── www/               # Static assets
└── README.md          # App documentation
```

### Design Patterns Implemented

| Pattern | Implementation | Benefit |
|---------|----------------|---------|
| **Shiny Modules** | Encapsulated UI/server components | Reusability, maintainability |
| **Reactive Programming** | `reactive()`, `reactiveVal()`, `observe()` | Efficient updates |
| **Dynamic UI** | `renderUI()`, `insertUI()` | Adaptive interfaces |
| **State Management** | `reactiveValues()` for complex state | Predictable data flow |
| **Error Handling** | `tryCatch()`, validation | Robust applications |

---

## 🛠️ Technical Stack

### Core Framework

| Package | Version | Purpose |
|---------|---------|---------|
| `shiny` | 1.8+ | Reactive web framework |
| `bslib` | 0.6+ | Bootstrap 5 theming |
| `bsicons` | 0.1+ | Bootstrap icons |

### Visualization

| Package | Purpose |
|---------|---------|
| `plotly` | Interactive charts |
| `leaflet` | Interactive maps |
| `DT` | Interactive tables |
| `ggplot2` | Statistical graphics |

### Data & Database

| Package | Purpose |
|---------|---------|
| `dplyr` | Data manipulation |
| `tidyr` | Data reshaping |
| `DBI` / `RSQLite` | Database operations |

### Specialized

| Package | Purpose |
|---------|---------|
| `shinyjs` | JavaScript utilities |
| `rpart` | Decision trees (ML app) |

---

## 📋 Skills Demonstrated

### Shiny Expertise

- ✅ **Reactive Programming** — Efficient reactive chains, `isolate()`, `debounce()`
- ✅ **Shiny Modules** — Encapsulated, reusable components
- ✅ **Dynamic UI** — Runtime UI generation based on data
- ✅ **File Operations** — Upload, download, CSV/RDS export
- ✅ **Real-time Updates** — `invalidateLater()`, streaming data

### Domain Knowledge

- ✅ **Healthcare Analytics** — Survival analysis, clinical trial monitoring
- ✅ **Financial Modeling** — Risk metrics, Monte Carlo simulation
- ✅ **Machine Learning** — Model training, evaluation, deployment
- ✅ **Geospatial Analysis** — Mapping, spatial data handling

### Software Engineering

- ✅ **Clean Code** — Consistent style, meaningful naming
- ✅ **Documentation** — Comprehensive READMEs, inline comments
- ✅ **Error Handling** — Graceful failures, user notifications
- ✅ **Performance** — Efficient data structures, lazy evaluation

---

## 📁 Repository Structure

```
shiny-portfolio/
├── README.md                    # This file
├── DEPENDENCIES.R               # Package installation script
├── LICENSE                      # MIT License
├── .gitignore
│
├── apps/
│   ├── 01-sales-dashboard/      # Business intelligence
│   ├── 02-data-explorer/        # Data science tool
│   ├── 03-geospatial-viz/       # Mapping application
│   ├── 04-task-manager/         # CRUD operations
│   ├── 05-realtime-monitor/     # Live monitoring
│   ├── 06-clinical-trials/      # Healthcare analytics
│   ├── 07-portfolio-analyzer/   # Financial analysis
│   └── 08-ml-workbench/         # Machine learning
│
└── shared/
    ├── themes/                  # Shared theming
    └── utils/                   # Common utilities
```

---

## 📈 Code Statistics

| Metric | Value |
|--------|-------|
| **Applications** | 8 |
| **R Source Files** | 25+ |
| **Lines of Code** | 7,000+ |
| **Shiny Modules** | 15+ |
| **Visualization Types** | 30+ |

---

## 🎨 UI/UX Principles

All applications follow modern UI/UX best practices:

- **Consistent Theming** — Bootstrap 5 via bslib with Flatly theme
- **Responsive Layouts** — `layout_columns()`, `layout_sidebar()`
- **Visual Hierarchy** — Value boxes for KPIs, cards for grouping
- **Interactive Feedback** — Loading states, notifications, tooltips
- **Accessibility** — Semantic HTML, proper contrast ratios

---

## 📄 License

This project is licensed under the **MIT License** — see the [LICENSE](LICENSE) file for details.

---

## 👤 Author

**David Bustos**

Senior Software Engineer | R Shiny Specialist

[![LinkedIn](https://img.shields.io/badge/LinkedIn-Connect-blue?style=flat&logo=linkedin)](https://linkedin.com)
[![GitHub](https://img.shields.io/badge/GitHub-Follow-black?style=flat&logo=github)](https://github.com)

---

## 🙏 Acknowledgments

- [Posit](https://posit.co/) for the Shiny framework
- [Bootstrap](https://getbootstrap.com/) for the UI framework
- [Plotly](https://plotly.com/) for interactive visualizations

---

<p align="center">
  <i>Built with precision using R Shiny</i>
</p>
