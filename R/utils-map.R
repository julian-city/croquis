# Internal map helpers used across multiple Shiny Modules

# Calculate marker radius from current zoom level
calculateMarkerSize <- function(zoom) {
  base_size <- 2
  adjusted_size <- base_size * (1.2^(zoom - 10))
  min(max(adjusted_size, 1), 15)
}

# JavaScript and CSS needed to draw OpenFreeMap's vector tiles in Leaflet
#
# MapLibre GL is pinned to 5.x: from version 6 on it is only distributed as an
# ES module, which cannot be loaded as an HTML dependency.
maplibreDependencies <- function() {
  www <- system.file("www", package = "croquis")
  list(
    htmltools::htmlDependency(
      name = "maplibre-gl",
      version = "5.24.2",
      src = c(file = file.path(www, "lib", "maplibre")),
      script = "maplibre-gl.js",
      stylesheet = "maplibre-gl.css",
      all_files = FALSE
    ),
    htmltools::htmlDependency(
      name = "maplibre-gl-leaflet",
      version = "0.1.4",
      src = c(file = file.path(www, "lib", "maplibre")),
      script = "leaflet-maplibre-gl.js",
      all_files = FALSE
    ),
    htmltools::htmlDependency(
      name = "croquis-basemap",
      version = unname(getNamespaceVersion("croquis")),
      src = c(file = file.path(www, "js")),
      script = "basemap.js",
      all_files = FALSE
    )
  )
}

# Add standard base map tile layers to a leaflet map
#
# The Positron basemap comes from OpenFreeMap (https://openfreemap.org), which
# is free and requires no API key. It is served as vector tiles, so it is drawn
# by MapLibre GL through inst/www/js/basemap.js instead of leaflet::addTiles().
# When the browser lacks WebGL or OpenFreeMap cannot be reached, the Esri World
# Gray Canvas raster basemap, which has a similar light gray look, takes over.
#
# @param map A leaflet map object.
# @param position Character string. Position of the layers control
#   widget on the map (default "topright").
# @return The map object with basemap tiles and layer control added.
addBaseMaps <- function(map, position = "topright") {
  # Must load after Leaflet itself, hence attached to the map and not the UI
  map$dependencies <- c(map$dependencies, maplibreDependencies())

  map |>
    leaflet::invokeMethod(
      data = NULL,
      method = "addVectorBaseMap",
      "https://tiles.openfreemap.org/styles/positron",
      "positron",
      "Positron",
      list(
        # Leaflet ignores maxZoom here unless minZoom is also set
        minZoom = 0,
        maxZoom = 20,
        attribution = paste(
          '<a href="https://openfreemap.org">OpenFreeMap</a>',
          '&copy; <a href="https://www.openmaptiles.org/">OpenMapTiles</a>',
          'Data from <a href="https://www.openstreetmap.org/copyright">',
          "OpenStreetMap</a>"
        )
      ),
      list(
        url = paste0(
          "https://server.arcgisonline.com/ArcGIS/rest/services/",
          "Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}"
        ),
        options = list(
          maxNativeZoom = 16,
          maxZoom = 18,
          attribution = "Tiles &copy; Esri &mdash; Esri, DeLorme, NAVTEQ"
        )
      )
    ) |>
    leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
    leaflet::addProviderTiles("OpenStreetMap.HOT", group = "OSM") |>
    leaflet::addLayersControl(
      baseGroups = c("Positron", "Satellite", "OSM"),
      position = position,
      options = leaflet::layersControlOptions(collapsed = FALSE)
    )
}

# Calculate click-proximity threshold (in degrees) based on zoom level.
# Converts a fixed screen-pixel tolerance to geographic degrees so the
# threshold matches visual proximity at every zoom level.
calculateThreshold <- function(zoom, pixels = 10) {
  degrees_per_pixel <- 360 / (256 * 2^zoom)
  pixels * degrees_per_pixel
}

routeLineWeight <- function(route_type) {
  switch(
    as.character(route_type),
    "1" = 5,
    "2" = 4,
    "0" = 3,
    2
  )
}

itineraryDrawOrder <- function(itin, routes) {
  route_type_lookup <- setNames(as.integer(routes$route_type), routes$route_id)
  route_name_lookup <- setNames(routes$route_short_name, routes$route_id)

  itin_route_types <- route_type_lookup[itin$route_id]
  itin_route_names <- route_name_lookup[itin$route_id]

  order(-itin_route_types, itin_route_names)
}
