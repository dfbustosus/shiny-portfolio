# Data Preparation for Geospatial Visualization
# Prepares multiple datasets for map visualization

# Dataset 1: Earthquakes (built-in)
prepare_earthquake_data <- function() {
  data <- datasets::quakes

  # Add descriptive columns
  data$id <- seq_len(nrow(data))
  data$magnitude_category <- cut(
    data$mag,
    breaks = c(0, 4.5, 5.0, 5.5, 6.0, Inf),
    labels = c("Light (< 4.5)", "Moderate (4.5-5.0)", "Strong (5.0-5.5)",
               "Major (5.5-6.0)", "Great (> 6.0)"),
    include.lowest = TRUE
  )

  data$depth_category <- cut(
    data$depth,
    breaks = c(0, 100, 300, 500, Inf),
    labels = c("Shallow (0-100km)", "Intermediate (100-300km)",
               "Deep (300-500km)", "Very Deep (> 500km)"),
    include.lowest = TRUE
  )

  # Add popup text
  data$popup <- sprintf(
    "<strong>Earthquake ID: %d</strong><br/>
    <b>Magnitude:</b> %.1f<br/>
    <b>Depth:</b> %d km<br/>
    <b>Stations:</b> %d<br/>
    <b>Location:</b> %.2f, %.2f",
    data$id, data$mag, data$depth, data$stations, data$lat, data$long
  )

  data
}

# Dataset 2: US Cities (synthetic based on real coordinates)
prepare_cities_data <- function() {
  cities <- data.frame(
    city = c("New York", "Los Angeles", "Chicago", "Houston", "Phoenix",
             "Philadelphia", "San Antonio", "San Diego", "Dallas", "San Jose",
             "Austin", "Jacksonville", "Fort Worth", "Columbus", "Charlotte",
             "Seattle", "Denver", "Boston", "Portland", "Miami"),
    state = c("NY", "CA", "IL", "TX", "AZ", "PA", "TX", "CA", "TX", "CA",
              "TX", "FL", "TX", "OH", "NC", "WA", "CO", "MA", "OR", "FL"),
    lat = c(40.7128, 34.0522, 41.8781, 29.7604, 33.4484, 39.9526, 29.4241,
            32.7157, 32.7767, 37.3382, 30.2672, 30.3322, 32.7555, 39.9612,
            35.2271, 47.6062, 39.7392, 42.3601, 45.5152, 25.7617),
    long = c(-74.0060, -118.2437, -87.6298, -95.3698, -112.0740, -75.1652,
             -98.4936, -117.1611, -96.7970, -121.8863, -97.7431, -81.6557,
             -97.3308, -82.9988, -80.8431, -122.3321, -104.9903, -71.0589,
             -122.6784, -80.1918),
    population = c(8336817, 3979576, 2693976, 2320268, 1680992, 1584064,
                   1547253, 1423851, 1343573, 1021795, 978908, 911507,
                   909585, 898553, 885708, 753675, 727211, 692600, 654741, 467963),
    region = c("Northeast", "West", "Midwest", "South", "West", "Northeast",
               "South", "West", "South", "West", "South", "South", "South",
               "Midwest", "South", "West", "West", "Northeast", "West", "South"),
    stringsAsFactors = FALSE
  )

  # Add popup text
  cities$popup <- sprintf(
    "<strong>%s, %s</strong><br/>
    <b>Population:</b> %s<br/>
    <b>Region:</b> %s",
    cities$city, cities$state,
    format(cities$population, big.mark = ","),
    cities$region
  )

  # Add size category
  cities$size_category <- cut(
    cities$population,
    breaks = c(0, 500000, 1000000, 2000000, 5000000, Inf),
    labels = c("Small", "Medium", "Large", "Major", "Mega"),
    include.lowest = TRUE
  )

  cities
}

# Dataset 3: World Volcanoes (curated subset)
prepare_volcano_data <- function() {
  volcanoes <- data.frame(
    name = c("Mount Fuji", "Mount Vesuvius", "Krakatoa", "Mount St. Helens",
             "Eyjafjallajökull", "Pinatubo", "Kilauea", "Etna", "Stromboli",
             "Mauna Loa", "Cotopaxi", "Popocatépetl", "Mount Rainier", "Teide",
             "Yellowstone"),
    country = c("Japan", "Italy", "Indonesia", "USA", "Iceland", "Philippines",
                "USA", "Italy", "Italy", "USA", "Ecuador", "Mexico", "USA",
                "Spain", "USA"),
    lat = c(35.3606, 40.8213, -6.1020, 46.1914, 63.6300, 15.1430, 19.4069,
            37.7510, 38.7890, 19.4756, -0.6830, 19.0225, 46.8523, 28.2724, 44.4280),
    long = c(138.7274, 14.4260, 105.4230, -122.1956, -19.6200, 120.3500,
             -155.2834, 14.9934, 15.2133, -155.6054, -78.4360, -98.6230,
             -121.7603, -16.6426, -110.5885),
    elevation = c(3776, 1281, 813, 2549, 1651, 1486, 1247, 3357, 926, 4169,
                  5897, 5426, 4392, 3718, 2805),
    last_eruption = c(1707, 1944, 1883, 1980, 2010, 1991, 2018, 2021, 2021,
                      1984, 2015, 2021, 1894, 1909, 640000),
    status = c("Active", "Active", "Active", "Active", "Active", "Active",
               "Active", "Active", "Active", "Active", "Active", "Active",
               "Active", "Active", "Active"),
    stringsAsFactors = FALSE
  )

  # Add popup text
  volcanoes$popup <- sprintf(
    "<strong>%s</strong><br/>
    <b>Country:</b> %s<br/>
    <b>Elevation:</b> %s m<br/>
    <b>Last Eruption:</b> %s",
    volcanoes$name, volcanoes$country,
    format(volcanoes$elevation, big.mark = ","),
    ifelse(volcanoes$last_eruption > 10000,
           paste0(format(volcanoes$last_eruption, big.mark = ","), " years ago"),
           as.character(volcanoes$last_eruption))
  )

  # Elevation category
  volcanoes$elevation_category <- cut(
    volcanoes$elevation,
    breaks = c(0, 1500, 3000, 4500, Inf),
    labels = c("Low (< 1.5km)", "Medium (1.5-3km)", "High (3-4.5km)", "Very High (> 4.5km)"),
    include.lowest = TRUE
  )

  volcanoes
}

# Get available datasets
get_available_datasets <- function() {
  list(
    earthquakes = list(
      name = "Fiji Earthquakes",
      description = "1,000 seismic events near Fiji since 1964",
      loader = prepare_earthquake_data,
      lat_col = "lat",
      long_col = "long",
      default_zoom = 4,
      center = c(-20, 180)
    ),
    cities = list(
      name = "US Major Cities",
      description = "Top 20 US cities by population",
      loader = prepare_cities_data,
      lat_col = "lat",
      long_col = "long",
      default_zoom = 3,
      center = c(39, -98)
    ),
    volcanoes = list(
      name = "World Volcanoes",
      description = "Notable active volcanoes around the world",
      loader = prepare_volcano_data,
      lat_col = "lat",
      long_col = "long",
      default_zoom = 2,
      center = c(20, 0)
    )
  )
}
