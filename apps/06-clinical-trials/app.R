# Clinical Trial Dashboard
# Healthcare analytics demonstrating survival analysis and patient cohort tracking
#
# Skills demonstrated:
# - Healthcare/Pharma domain expertise
# - Survival analysis visualization (Kaplan-Meier)
# - Patient-level data management
# - Regulatory-style reporting
# - Advanced statistical visualizations

library(shiny)
library(bslib)
library(bsicons)
library(plotly)
library(dplyr)
library(tidyr)
library(DT)

# Source data generator
source("R/data_generator.R")

# Generate trial data
patients <- generate_patient_data(n_patients = 500)
adverse_events <- generate_adverse_events(patients)
lab_data <- generate_lab_data(patients)

# Color scheme for treatment arms
TREATMENT_COLORS <- c(
  "Treatment A" = "#2E86AB",
  "Treatment B" = "#A23B72",
  "Placebo" = "#F18F01"
)

# ============================================================================
# Helper Functions
# ============================================================================

# Simple Kaplan-Meier estimator
kaplan_meier <- function(time, event) {
  # Sort by time
  ord <- order(time)
  time <- time[ord]
  event <- event[ord]

  unique_times <- unique(time[event == 1])
  unique_times <- sort(unique_times)

  n_risk <- sapply(unique_times, function(t) sum(time >= t))
  n_event <- sapply(unique_times, function(t) sum(time == t & event == 1))

  survival <- cumprod(1 - n_event / n_risk)

  data.frame(
    time = c(0, unique_times),
    survival = c(1, survival),
    n_risk = c(length(time), n_risk),
    n_event = c(0, n_event)
  )
}

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "Clinical Trial Dashboard",
  id = "nav",

 theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2E86AB",
    secondary = "#1B4965",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  header = tags$style(HTML("
    .metric-highlight {
      border-left: 4px solid var(--bs-primary);
      padding-left: 1rem;
    }
    .km-plot { background: white; }
  ")),

  # Overview Panel
  nav_panel(
    title = "Overview",
    icon = bsicons::bs_icon("speedometer2"),

    # KPI Row
    layout_column_wrap(
      width = 1/5,
      fill = FALSE,
      value_box(
        title = "Total Enrolled",
        value = nrow(patients),
        showcase = bsicons::bs_icon("people"),
        theme = "primary"
      ),
      value_box(
        title = "Active Patients",
        value = sum(patients$status != "Event"),
        showcase = bsicons::bs_icon("person-check"),
        theme = "success"
      ),
      value_box(
        title = "Events Observed",
        value = sum(patients$event),
        showcase = bsicons::bs_icon("exclamation-triangle"),
        theme = "warning"
      ),
      value_box(
        title = "Week 12 Response",
        value = paste0(round(mean(patients$week12_response == "Responder", na.rm = TRUE) * 100, 1), "%"),
        showcase = bsicons::bs_icon("graph-up-arrow"),
        theme = "info"
      ),
      value_box(
        title = "Median Follow-up",
        value = paste0(round(median(patients$follow_up_days)), " days"),
        showcase = bsicons::bs_icon("calendar-check"),
        theme = "secondary"
      )
    ),

    # Charts Row 1
    layout_columns(
      col_widths = c(8, 4),

      card(
        card_header("Enrollment Over Time"),
        card_body(
          plotlyOutput("enrollment_chart", height = "300px")
        )
      ),
      card(
        card_header("Enrollment by Treatment Arm"),
        card_body(
          plotlyOutput("treatment_pie", height = "300px")
        )
      )
    ),

    # Charts Row 2
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Enrollment by Site"),
        card_body(
          plotlyOutput("site_bar", height = "280px")
        )
      ),
      card(
        card_header("Patient Demographics"),
        card_body(
          plotlyOutput("demographics_chart", height = "280px")
        )
      )
    )
  ),

  # Efficacy Panel
  nav_panel(
    title = "Efficacy",
    icon = bsicons::bs_icon("graph-up"),

    # Filters
    card(
      card_body(
        class = "py-2",
        layout_columns(
          col_widths = c(4, 4, 4),
          checkboxGroupInput(
            "efficacy_treatments",
            "Treatment Arms:",
            choices = unique(patients$treatment_arm),
            selected = unique(patients$treatment_arm),
            inline = TRUE
          ),
          selectInput(
            "efficacy_site",
            "Site:",
            choices = c("All Sites" = "", sort(unique(patients$site))),
            selected = ""
          ),
          div()
        )
      )
    ),

    # Survival Analysis
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Kaplan-Meier Survival Curves"),
        card_body(
          plotlyOutput("km_plot", height = "400px")
        )
      ),
      card(
        card_header("Survival Summary"),
        card_body(
          DTOutput("survival_table")
        )
      )
    ),

    # Response Analysis
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Week 12 Response Rate by Treatment"),
        card_body(
          plotlyOutput("response_bar", height = "300px")
        )
      ),
      card(
        card_header("Change from Baseline"),
        card_body(
          plotlyOutput("cfb_boxplot", height = "300px")
        )
      )
    )
  ),

  # Safety Panel
  nav_panel(
    title = "Safety",
    icon = bsicons::bs_icon("shield-exclamation"),

    # Safety summary cards
    layout_column_wrap(
      width = 1/4,
      fill = FALSE,
      value_box(
        title = "Total AEs",
        value = nrow(adverse_events),
        showcase = bsicons::bs_icon("exclamation-circle"),
        theme = "warning"
      ),
      value_box(
        title = "Patients with AEs",
        value = length(unique(adverse_events$patient_id)),
        showcase = bsicons::bs_icon("person-exclamation"),
        theme = "warning"
      ),
      value_box(
        title = "Serious AEs",
        value = sum(patients$serious_ae),
        showcase = bsicons::bs_icon("exclamation-octagon"),
        theme = "danger"
      ),
      value_box(
        title = "AE Rate",
        value = paste0(round(length(unique(adverse_events$patient_id)) / nrow(patients) * 100, 1), "%"),
        showcase = bsicons::bs_icon("percent"),
        theme = "info"
      )
    ),

    # AE Charts
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Adverse Events by Type"),
        card_body(
          plotlyOutput("ae_type_chart", height = "350px")
        )
      ),
      card(
        card_header("AE Severity Distribution"),
        card_body(
          plotlyOutput("ae_severity_chart", height = "350px")
        )
      )
    ),

    # AE Table
    card(
      card_header("Adverse Events Summary Table"),
      card_body(
        DTOutput("ae_table")
      )
    )
  ),

  # Labs Panel
  nav_panel(
    title = "Laboratory",
    icon = bsicons::bs_icon("droplet"),

    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Biomarker Over Time by Treatment"),
        card_body(
          plotlyOutput("biomarker_trend", height = "350px")
        )
      ),
      card(
        card_header("Hemoglobin Distribution"),
        card_body(
          plotlyOutput("hgb_boxplot", height = "350px")
        )
      )
    ),

    card(
      card_header("Laboratory Data Table"),
      card_body(
        DTOutput("lab_table")
      )
    )
  ),

  # Patient Listing
  nav_panel(
    title = "Patient Data",
    icon = bsicons::bs_icon("table"),

    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Patient Listing"),
        downloadButton("download_patients", "Export CSV", class = "btn-sm btn-primary")
      ),
      card_body(
        DTOutput("patient_table")
      )
    )
  ),

  # About
  nav_panel(
    title = "About",
    icon = bsicons::bs_icon("info-circle"),

    layout_column_wrap(
      width = 1/2,
      card(
        card_header("About This Dashboard"),
        card_body(
          h4("Clinical Trial Dashboard"),
          p("A comprehensive dashboard for monitoring clinical trial data,
            demonstrating healthcare analytics and regulatory reporting capabilities."),
          h5("Features"),
          tags$ul(
            tags$li("Real-time enrollment tracking"),
            tags$li("Kaplan-Meier survival analysis"),
            tags$li("Response rate analysis"),
            tags$li("Safety monitoring (adverse events)"),
            tags$li("Laboratory data visualization"),
            tags$li("Patient-level data export")
          )
        )
      ),
      card(
        card_header("Technical Implementation"),
        card_body(
          h5("Healthcare Analytics Patterns"),
          tags$ul(
            tags$li(tags$strong("Survival Analysis"), " - Kaplan-Meier curves"),
            tags$li(tags$strong("Cohort Comparison"), " - Treatment arm analysis"),
            tags$li(tags$strong("Safety Monitoring"), " - AE tracking and classification"),
            tags$li(tags$strong("Longitudinal Data"), " - Lab values over time")
          ),
          h5("Compliance Considerations"),
          tags$ul(
            tags$li("CDISC-like data structure"),
            tags$li("Audit-ready visualizations"),
            tags$li("Export capabilities for regulatory submission")
          )
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(
    tags$a(
      bsicons::bs_icon("github"),
      " Source",
      href = "https://github.com",
      target = "_blank",
      class = "nav-link"
    )
  )
)

# ============================================================================
# Server
# ============================================================================

server <- function(input, output, session) {

  # Filtered patient data
  filtered_patients <- reactive({
    data <- patients

    if (length(input$efficacy_treatments) > 0) {
      data <- data %>% filter(treatment_arm %in% input$efficacy_treatments)
    }

    if (!is.null(input$efficacy_site) && input$efficacy_site != "") {
      data <- data %>% filter(site == input$efficacy_site)
    }

    data
  })

  # ========== Overview Charts ==========

  output$enrollment_chart <- renderPlotly({
    enrollment <- patients %>%
      mutate(month = format(enrollment_date, "%Y-%m")) %>%
      group_by(month, treatment_arm) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(month) %>%
      group_by(treatment_arm) %>%
      mutate(cumulative = cumsum(n))

    plot_ly(enrollment, x = ~month, y = ~cumulative, color = ~treatment_arm,
            colors = TREATMENT_COLORS, type = "scatter", mode = "lines+markers",
            hovertemplate = "%{y} patients<extra>%{fullData.name}</extra>") %>%
      layout(
        xaxis = list(title = "Month", tickangle = -45),
        yaxis = list(title = "Cumulative Enrollment"),
        legend = list(orientation = "h", y = -0.2),
        hovermode = "x unified",
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$treatment_pie <- renderPlotly({
    by_treatment <- patients %>%
      group_by(treatment_arm) %>%
      summarise(n = n(), .groups = "drop")

    plot_ly(by_treatment, labels = ~treatment_arm, values = ~n, type = "pie",
            marker = list(colors = unname(TREATMENT_COLORS[by_treatment$treatment_arm])),
            textinfo = "label+percent",
            hovertemplate = "%{label}<br>%{value} patients<br>%{percent}<extra></extra>") %>%
      layout(showlegend = FALSE) %>%
      config(displayModeBar = FALSE)
  })

  output$site_bar <- renderPlotly({
    by_site <- patients %>%
      group_by(site) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(desc(n))

    plot_ly(by_site, x = ~reorder(site, n), y = ~n, type = "bar",
            marker = list(color = "#2E86AB"),
            hovertemplate = "%{x}<br>%{y} patients<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Patients"),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$demographics_chart <- renderPlotly({
    plot_ly(patients, x = ~age, color = ~sex, type = "histogram",
            alpha = 0.7, nbinsx = 20,
            colors = c("Male" = "#2E86AB", "Female" = "#A23B72")) %>%
      layout(
        barmode = "overlay",
        xaxis = list(title = "Age (years)"),
        yaxis = list(title = "Count"),
        legend = list(orientation = "h", y = 1.1),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ========== Efficacy Charts ==========

  output$km_plot <- renderPlotly({
    data <- filtered_patients()

    if (nrow(data) == 0) {
      return(plot_ly() %>% layout(title = "No data available"))
    }

    # Calculate KM curves by treatment
    treatments <- unique(data$treatment_arm)
    km_data <- lapply(treatments, function(trt) {
      subset_data <- data %>% filter(treatment_arm == trt)
      km <- kaplan_meier(subset_data$follow_up_days, subset_data$event)
      km$treatment_arm <- trt
      km
    })
    km_combined <- do.call(rbind, km_data)

    p <- plot_ly()

    for (trt in treatments) {
      km_trt <- km_combined %>% filter(treatment_arm == trt)
      p <- p %>%
        add_trace(data = km_trt, x = ~time, y = ~survival, type = "scatter",
                  mode = "lines", name = trt, line = list(shape = "hv", width = 2),
                  color = I(TREATMENT_COLORS[trt]),
                  hovertemplate = paste0(trt, "<br>Time: %{x} days<br>Survival: %{y:.1%}<extra></extra>"))
    }

    p %>%
      layout(
        xaxis = list(title = "Time (days)", gridcolor = "#f0f0f0"),
        yaxis = list(title = "Survival Probability", range = c(0, 1), tickformat = ".0%", gridcolor = "#f0f0f0"),
        legend = list(x = 0.8, y = 0.95),
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$survival_table <- renderDT({
    data <- filtered_patients()

    summary_data <- data %>%
      group_by(`Treatment Arm` = treatment_arm) %>%
      summarise(
        N = n(),
        Events = sum(event),
        `Event Rate` = paste0(round(mean(event) * 100, 1), "%"),
        `Median Follow-up` = paste0(round(median(follow_up_days)), " days"),
        .groups = "drop"
      )

    datatable(summary_data, options = list(dom = 't', ordering = FALSE),
              rownames = FALSE, class = "compact")
  })

  output$response_bar <- renderPlotly({
    data <- filtered_patients() %>%
      filter(week12_response != "Pending") %>%
      group_by(treatment_arm) %>%
      summarise(
        responders = sum(week12_response == "Responder"),
        total = n(),
        rate = responders / total,
        .groups = "drop"
      )

    plot_ly(data, x = ~treatment_arm, y = ~rate, type = "bar",
            marker = list(color = unname(TREATMENT_COLORS[data$treatment_arm])),
            text = ~paste0(round(rate * 100, 1), "%"),
            textposition = "outside",
            hovertemplate = "%{x}<br>Response Rate: %{y:.1%}<br>(%{customdata[0]}/%{customdata[1]})<extra></extra>",
            customdata = ~cbind(responders, total)) %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Response Rate", tickformat = ".0%", range = c(0, 1)),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$cfb_boxplot <- renderPlotly({
    data <- filtered_patients()

    plot_ly(data, x = ~treatment_arm, y = ~change_from_baseline, type = "box",
            color = ~treatment_arm, colors = TREATMENT_COLORS,
            hovertemplate = "%{y:.1f}<extra>%{x}</extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Change from Baseline"),
        showlegend = FALSE,
        plot_bgcolor = "white"
      ) %>%
      add_hline(y = 0, line = list(dash = "dash", color = "gray")) %>%
      config(displayModeBar = FALSE)
  })

  # ========== Safety Charts ==========

  output$ae_type_chart <- renderPlotly({
    ae_summary <- adverse_events %>%
      group_by(ae_type, treatment_arm) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(desc(n))

    plot_ly(ae_summary, x = ~ae_type, y = ~n, color = ~treatment_arm,
            colors = TREATMENT_COLORS, type = "bar",
            hovertemplate = "%{x}<br>%{y} events<extra>%{fullData.name}</extra>") %>%
      layout(
        barmode = "group",
        xaxis = list(title = "", tickangle = -45),
        yaxis = list(title = "Number of Events"),
        legend = list(orientation = "h", y = -0.3),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$ae_severity_chart <- renderPlotly({
    severity_summary <- adverse_events %>%
      group_by(severity, treatment_arm) %>%
      summarise(n = n(), .groups = "drop")

    severity_summary$severity <- factor(severity_summary$severity,
                                       levels = c("Mild", "Moderate", "Severe"))

    plot_ly(severity_summary, x = ~treatment_arm, y = ~n, color = ~severity,
            colors = c("Mild" = "#18BC9C", "Moderate" = "#F39C12", "Severe" = "#E74C3C"),
            type = "bar",
            hovertemplate = "%{y} events<extra>%{fullData.name}</extra>") %>%
      layout(
        barmode = "stack",
        xaxis = list(title = ""),
        yaxis = list(title = "Number of Events"),
        legend = list(orientation = "h", y = -0.2),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$ae_table <- renderDT({
    ae_crosstab <- adverse_events %>%
      group_by(ae_type, treatment_arm) %>%
      summarise(n = n(), .groups = "drop") %>%
      pivot_wider(names_from = treatment_arm, values_from = n, values_fill = 0) %>%
      arrange(desc(rowSums(select(., -ae_type))))

    datatable(ae_crosstab, options = list(pageLength = 10, dom = 'tip'),
              rownames = FALSE, colnames = c("Adverse Event" = "ae_type"),
              class = "compact")
  })

  # ========== Labs Charts ==========

  output$biomarker_trend <- renderPlotly({
    biomarker_summary <- lab_data %>%
      group_by(visit, treatment_arm) %>%
      summarise(
        mean_val = mean(biomarker, na.rm = TRUE),
        se = sd(biomarker, na.rm = TRUE) / sqrt(n()),
        .groups = "drop"
      )

    biomarker_summary$visit <- factor(biomarker_summary$visit,
                                     levels = c("Baseline", "Week 4", "Week 8", "Week 12"))

    plot_ly(biomarker_summary, x = ~visit, y = ~mean_val, color = ~treatment_arm,
            colors = TREATMENT_COLORS, type = "scatter", mode = "lines+markers",
            error_y = list(array = ~se, color = "#666"),
            hovertemplate = "%{y:.1f} (SE: %{error_y.array:.1f})<extra>%{fullData.name}</extra>") %>%
      layout(
        xaxis = list(title = "Visit"),
        yaxis = list(title = "Biomarker (Mean ± SE)"),
        legend = list(orientation = "h", y = -0.2),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$hgb_boxplot <- renderPlotly({
    lab_data$visit <- factor(lab_data$visit,
                            levels = c("Baseline", "Week 4", "Week 8", "Week 12"))

    plot_ly(lab_data, x = ~visit, y = ~hemoglobin, color = ~treatment_arm,
            colors = TREATMENT_COLORS, type = "box",
            hovertemplate = "%{y:.1f}<extra></extra>") %>%
      layout(
        boxmode = "group",
        xaxis = list(title = "Visit"),
        yaxis = list(title = "Hemoglobin (g/dL)"),
        legend = list(orientation = "h", y = -0.2),
        plot_bgcolor = "white"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$lab_table <- renderDT({
    datatable(
      lab_data %>% select(-day),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE,
      class = "compact"
    ) %>%
      formatRound(columns = c("biomarker", "hemoglobin", "wbc"), digits = 1)
  })

  # ========== Patient Table ==========

  output$patient_table <- renderDT({
    display_data <- patients %>%
      select(
        `Patient ID` = patient_id,
        Site = site,
        Treatment = treatment_arm,
        Age = age,
        Sex = sex,
        `Enrolled` = enrollment_date,
        `Follow-up (days)` = follow_up_days,
        Status = status,
        `Week 12 Response` = week12_response
      )

    datatable(
      display_data,
      options = list(pageLength = 20, scrollX = TRUE, dom = 'Bfrtip'),
      rownames = FALSE,
      filter = "top",
      class = "compact"
    )
  })

  output$download_patients <- downloadHandler(
    filename = function() {
      paste0("patient_listing_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      write.csv(patients, file, row.names = FALSE)
    }
  )
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
