# tests/testthat/helper-routes.R
# Shared by the tests of the routes module

# Run expr in the routes module, on a copy of the Mile End example
with_routes_module <- function(expr) {
  network <- croquis::mileend
  # Same preparation as when the app loads a project
  network$itin <- sf::st_transform(network$itin, 4326)
  network$stops <- sf::st_transform(network$stops, 4326)
  network$stop_seq$stop_name <- network$stops$stop_name[
    match(network$stop_seq$stop_id, network$stops$stop_id)
  ]
  store <- shiny::reactiveVal(network)
  shiny::testServer(
    routesServer,
    args = list(
      ssfs = store,
      map_center = shiny::reactiveVal(list(lng = -73.6, lat = 45.5)),
      current_zoom = shiny::reactiveVal(12),
      routing_server = shiny::reactiveVal("OSRM"),
      carto_key = shiny::reactiveVal(""),
      lang = shiny::reactiveVal("en")
    ),
    expr = {{ expr }}
  )
}

# Click on the pencil of the first Mile End itinerary
edit_first <- list(id = "119_0_1")
