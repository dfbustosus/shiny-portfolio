# Geospatial Visualization App

An interactive mapping application demonstrating Leaflet integration with R Shiny.

## Features

- **Multiple Datasets**:
  - Fiji Earthquakes: 1,000 seismic events with magnitude and depth data
  - US Major Cities: Top 20 cities by population
  - World Volcanoes: Notable active volcanoes worldwide

- **Map Controls**:
  - 5 tile providers (OpenStreetMap, CartoDB, Esri)
  - Marker clustering for large datasets
  - Adjustable marker opacity

- **Dynamic Filtering**:
  - Dataset-specific filters
  - Real-time map updates
  - Statistics panel

- **Interactive Elements**:
  - Click markers for detailed popups
  - Color-coded markers by value
  - Size encoding for magnitude/population

## Technical Highlights

### Architecture
- **Leaflet Integration**: Full reactive integration with `leaflet` and `leafletProxy`
- **Dynamic UI**: Filter controls change based on selected dataset
- **Efficient Updates**: Uses `leafletProxy` to update markers without re-rendering entire map

### Technologies
- `leaflet` - Interactive maps with marker clustering
- `shiny` - Reactive framework
- `bslib` - Bootstrap 5 theming
- `DT` - Data tables
- `dplyr` - Data manipulation

## File Structure

```
03-geospatial-viz/
├── app.R                    # Main application
├── R/
│   └── data_preparation.R   # Dataset loaders and preparation
├── www/                     # Static assets
└── README.md
```

## Running the App

```r
# From the app directory
shiny::runApp()

# Or from parent directory
shiny::runApp("apps/03-geospatial-viz")
```

## Datasets

### Fiji Earthquakes
- Source: R built-in `quakes` dataset
- Fields: latitude, longitude, depth, magnitude, stations
- Filters: magnitude range, depth range
- Color encoding: magnitude or depth

### US Major Cities
- Source: Curated dataset of top 20 US cities
- Fields: city, state, population, region, coordinates
- Filters: region selection, population range
- Color encoding: population

### World Volcanoes
- Source: Curated dataset of 15 notable volcanoes
- Fields: name, country, elevation, last eruption, coordinates
- Filters: country, elevation range
- Color encoding: elevation

## Map Tile Providers

1. **OpenStreetMap** - Standard street map
2. **CartoDB Positron** - Light, minimal style (default)
3. **CartoDB Dark Matter** - Dark theme
4. **Esri World Imagery** - Satellite imagery
5. **Esri World Topo** - Topographic map
