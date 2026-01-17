# Geospatial Visualization App
# Interactive mapping with Leaflet
#
# Skills demonstrated:
# - Leaflet integration for interactive maps
# - Marker clustering and custom icons
# - Dynamic filtering
# - Multiple map tile providers
# - Color-coded markers by category

library(shiny)
library(bslib)
library(bsicons)
library(leaflet)
library(dplyr)
library(DT)

# Source data preparation
source("R/data_preparation.R")

# Load available datasets
DATASETS <- get_available_datasets()

# Color palettes
EARTHQUAKE_COLORS <- c("#fee08b", "#fdae61", "#f46d43", "#d73027", "#a50026")
CITY_COLORS <- c("#2166ac", "#4393c3", "#92c5de", "#d1e5f0", "#f7f7f7")
VOLCANO_COLORS <- c("#7fc97f", "#beaed4", "#fdc086", "#ffff99")

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "Geospatial Explorer",
  id = "nav",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#27AE60",
    secondary = "#2C3E50",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  # Map panel
  nav_panel(
    title = "Map",
    icon = bsicons::bs_icon("geo-alt"),

    layout_sidebar(
      sidebar = sidebar(
        width = 300,

        # Dataset selection
        card(
          card_body(
            class = "p-2",
            selectInput(
              "dataset",
              "Select Dataset",
              choices = setNames(
                names(DATASETS),
                sapply(DATASETS, function(x) x$name)
              ),
              selected = "earthquakes"
            ),
            uiOutput("dataset_description")
          )
        ),

        # Map controls
        card(
          card_header("Map Settings"),
          card_body(
            selectInput(
              "tile_provider",
              "Map Style",
              choices = c(
                "OpenStreetMap" = "OpenStreetMap",
                "CartoDB Positron" = "CartoDB.Positron",
                "CartoDB Dark" = "CartoDB.DarkMatter",
                "Esri World Imagery" = "Esri.WorldImagery",
                "Esri Topo" = "Esri.WorldTopoMap"
              ),
              selected = "CartoDB.Positron"
            ),
            checkboxInput("cluster_markers", "Cluster markers", value = TRUE),
            sliderInput(
              "marker_opacity",
              "Marker opacity",
              min = 0.3, max = 1, value = 0.8, step = 0.1
            )
          )
        ),

        # Filters (dynamic based on dataset)
        uiOutput("filter_panel"),

        # Statistics
        card(
          card_header("Statistics"),
          card_body(
            verbatimTextOutput("stats_output")
          )
        )
      ),

      # Main map
      card(
        card_body(
          class = "p-0",
          leafletOutput("map", height = "calc(100vh - 150px)")
        )
      )
    )
  ),

  # Data table panel
  nav_panel(
    title = "Data",
    icon = bsicons::bs_icon("table"),

    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Data Table"),
        downloadButton("download_data", "Download CSV", class = "btn-sm btn-primary")
      ),
      card_body(
        DTOutput("data_table")
      )
    )
  ),

  # About panel
  nav_panel(
    title = "About",
    icon = bsicons::bs_icon("info-circle"),

    layout_column_wrap(
      width = 1/2,
      card(
        card_header("About This App"),
        card_body(
          h4("Geospatial Explorer"),
          p("An interactive mapping application demonstrating Leaflet
            integration with R Shiny."),
          h5("Features"),
          tags$ul(
            tags$li("Multiple datasets: Earthquakes, Cities, Volcanoes"),
            tags$li("5 different map tile providers"),
            tags$li("Marker clustering for large datasets"),
            tags$li("Color-coded markers by category"),
            tags$li("Interactive popups with detailed information"),
            tags$li("Dynamic filtering controls")
          )
        )
      ),
      card(
        card_header("Technical Stack"),
        card_body(
          h5("Technologies Used"),
          tags$ul(
            tags$li(tags$strong("leaflet"), " - Interactive maps"),
            tags$li(tags$strong("shiny"), " - Reactive framework"),
            tags$li(tags$strong("bslib"), " - Modern theming"),
            tags$li(tags$strong("DT"), " - Data tables")
          ),
          h5("Map Features"),
          tags$ul(
            tags$li("Multiple tile providers (OSM, CartoDB, Esri)"),
            tags$li("Marker clustering with leaflet.markercluster"),
            tags$li("Circle markers with size encoding"),
            tags$li("Custom popup formatting")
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

  # Current dataset configuration
  dataset_config <- reactive({
    DATASETS[[input$dataset]]
  })

  # Load data for selected dataset
  raw_data <- reactive({
    dataset_config()$loader()
  })

  # Dataset description
  output$dataset_description <- renderUI({
    config <- dataset_config()
    tags$p(class = "text-muted small mb-0", config$description)
  })

  # Dynamic filter panel based on dataset
  output$filter_panel <- renderUI({
    data <- raw_data()
    dataset <- input$dataset

    if (dataset == "earthquakes") {
      card(
        card_header("Filters"),
        card_body(
          sliderInput(
            "mag_range",
            "Magnitude Range",
            min = floor(min(data$mag)),
            max = ceiling(max(data$mag)),
            value = c(floor(min(data$mag)), ceiling(max(data$mag))),
            step = 0.1
          ),
          sliderInput(
            "depth_range",
            "Depth Range (km)",
            min = 0,
            max = ceiling(max(data$depth) / 100) * 100,
            value = c(0, ceiling(max(data$depth) / 100) * 100),
            step = 50
          ),
          selectInput(
            "color_by_eq",
            "Color by",
            choices = c("Magnitude" = "mag", "Depth" = "depth"),
            selected = "mag"
          )
        )
      )
    } else if (dataset == "cities") {
      card(
        card_header("Filters"),
        card_body(
          checkboxGroupInput(
            "region_filter",
            "Regions",
            choices = unique(data$region),
            selected = unique(data$region)
          ),
          sliderInput(
            "pop_range",
            "Population Range",
            min = 0,
            max = ceiling(max(data$population) / 1000000) * 1000000,
            value = c(0, ceiling(max(data$population) / 1000000) * 1000000),
            step = 100000,
            pre = "",
            post = ""
          )
        )
      )
    } else if (dataset == "volcanoes") {
      card(
        card_header("Filters"),
        card_body(
          selectInput(
            "country_filter",
            "Country",
            choices = c("All" = "", sort(unique(data$country))),
            selected = ""
          ),
          sliderInput(
            "elevation_range",
            "Elevation Range (m)",
            min = 0,
            max = ceiling(max(data$elevation) / 1000) * 1000,
            value = c(0, ceiling(max(data$elevation) / 1000) * 1000),
            step = 500
          )
        )
      )
    }
  })

  # Filtered data
  filtered_data <- reactive({
    data <- raw_data()
    dataset <- input$dataset

    if (dataset == "earthquakes") {
      if (!is.null(input$mag_range)) {
        data <- data %>%
          filter(mag >= input$mag_range[1], mag <= input$mag_range[2])
      }
      if (!is.null(input$depth_range)) {
        data <- data %>%
          filter(depth >= input$depth_range[1], depth <= input$depth_range[2])
      }
    } else if (dataset == "cities") {
      if (!is.null(input$region_filter) && length(input$region_filter) > 0) {
        data <- data %>%
          filter(region %in% input$region_filter)
      }
      if (!is.null(input$pop_range)) {
        data <- data %>%
          filter(population >= input$pop_range[1], population <= input$pop_range[2])
      }
    } else if (dataset == "volcanoes") {
      if (!is.null(input$country_filter) && input$country_filter != "") {
        data <- data %>%
          filter(country == input$country_filter)
      }
      if (!is.null(input$elevation_range)) {
        data <- data %>%
          filter(elevation >= input$elevation_range[1],
                 elevation <= input$elevation_range[2])
      }
    }

    data
  })

  # Statistics output
  output$stats_output <- renderText({
    data <- filtered_data()
    dataset <- input$dataset

    if (dataset == "earthquakes") {
      paste0(
        "Points: ", nrow(data), "\n",
        "Avg Magnitude: ", round(mean(data$mag), 2), "\n",
        "Avg Depth: ", round(mean(data$depth), 0), " km\n",
        "Max Magnitude: ", max(data$mag)
      )
    } else if (dataset == "cities") {
      paste0(
        "Cities: ", nrow(data), "\n",
        "Total Pop: ", format(sum(data$population), big.mark = ","), "\n",
        "Avg Pop: ", format(round(mean(data$population)), big.mark = ","), "\n",
        "Regions: ", length(unique(data$region))
      )
    } else if (dataset == "volcanoes") {
      paste0(
        "Volcanoes: ", nrow(data), "\n",
        "Countries: ", length(unique(data$country)), "\n",
        "Avg Elevation: ", format(round(mean(data$elevation)), big.mark = ","), " m\n",
        "Max Elevation: ", format(max(data$elevation), big.mark = ","), " m"
      )
    }
  })

  # Main map
  output$map <- renderLeaflet({
    config <- dataset_config()

    leaflet() %>%
      addProviderTiles(input$tile_provider) %>%
      setView(
        lng = config$center[2],
        lat = config$center[1],
        zoom = config$default_zoom
      )
  })

  # Update markers when data or settings change
  observe({
    data <- filtered_data()
    config <- dataset_config()
    dataset <- input$dataset

    # Clear existing markers
    leafletProxy("map") %>%
      clearMarkers() %>%
      clearMarkerClusters()

    if (nrow(data) == 0) return()

    # Determine color palette and values
    if (dataset == "earthquakes") {
      color_var <- if (!is.null(input$color_by_eq)) input$color_by_eq else "mag"
      color_values <- data[[color_var]]
      pal <- colorNumeric(EARTHQUAKE_COLORS, domain = color_values)
      radius <- sqrt(data$mag) * 4
    } else if (dataset == "cities") {
      color_var <- "population"
      color_values <- data$population
      pal <- colorNumeric(rev(CITY_COLORS), domain = color_values)
      radius <- sqrt(data$population / 100000) * 3
    } else if (dataset == "volcanoes") {
      color_var <- "elevation"
      color_values <- data$elevation
      pal <- colorNumeric(VOLCANO_COLORS, domain = color_values)
      radius <- 8
    }

    # Add markers
    proxy <- leafletProxy("map", data = data)

    if (input$cluster_markers && nrow(data) > 20) {
      proxy %>%
        addCircleMarkers(
          lng = ~get(config$long_col),
          lat = ~get(config$lat_col),
          radius = radius,
          color = ~pal(color_values),
          fillColor = ~pal(color_values),
          fillOpacity = input$marker_opacity,
          weight = 1,
          popup = ~popup,
          clusterOptions = markerClusterOptions()
        )
    } else {
      proxy %>%
        addCircleMarkers(
          lng = ~get(config$long_col),
          lat = ~get(config$lat_col),
          radius = radius,
          color = ~pal(color_values),
          fillColor = ~pal(color_values),
          fillOpacity = input$marker_opacity,
          weight = 1,
          popup = ~popup
        )
    }

    # Add legend
    proxy %>%
      clearControls() %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = color_values,
        title = if (dataset == "earthquakes" && color_var == "mag") "Magnitude"
                else if (dataset == "earthquakes" && color_var == "depth") "Depth (km)"
                else if (dataset == "cities") "Population"
                else "Elevation (m)",
        opacity = 0.8
      )
  })

  # Update tile provider
  observeEvent(input$tile_provider, {
    leafletProxy("map") %>%
      clearTiles() %>%
      addProviderTiles(input$tile_provider)
  })

  # Recenter map when dataset changes
  observeEvent(input$dataset, {
    config <- dataset_config()
    leafletProxy("map") %>%
      setView(
        lng = config$center[2],
        lat = config$center[1],
        zoom = config$default_zoom
      )
  })

  # Data table
  output$data_table <- renderDT({
    data <- filtered_data()
    # Remove popup column for cleaner display
    data <- data[, !names(data) %in% "popup"]

    datatable(
      data,
      options = list(
        pageLength = 20,
        scrollX = TRUE,
        dom = 'Bfrtip'
      ),
      rownames = FALSE,
      class = "display compact"
    )
  })

  # Download handler
  output$download_data <- downloadHandler(
    filename = function() {
      paste0(input$dataset, "_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      data <- filtered_data()
      data <- data[, !names(data) %in% "popup"]
      write.csv(data, file, row.names = FALSE)
    }
  )
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
