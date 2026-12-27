# Generate a route segment between two points using routing or straight line
#
# @param from_point Numeric vector c(lng, lat)
# @param to_point Numeric vector c(lng, lat)
# @param drawing_mode "network" or "free"
# @param routing_server "OSRM" or "Valhalla"
generateRouteSegment <- function(
  from_point,
  to_point,
  drawing_mode = c("network", "free"),
  routing_server = c("Valhalla", "OSRM")
) {
  drawing_mode <- match.arg(drawing_mode)
  routing_server <- match.arg(routing_server)

  straight_line <- function() {
    data.frame(
      lng = c(from_point[1], to_point[1]),
      lat = c(from_point[2], to_point[2])
    )
  }

  if (drawing_mode != "network") {
    return(straight_line())
  }

  from_sf <- st_sf(geometry = st_sfc(st_point(from_point), crs = 4326))
  to_sf <- st_sf(geometry = st_sfc(st_point(to_point), crs = 4326))

  call_routing <- function() {
    if (routing_server == "OSRM") {
      osrm::osrmRoute(src = from_sf, dst = to_sf, overview = "full")
    } else {
      valh::vl_route(src = from_sf, dst = to_sf)
    }
  }

  # Try twice: transient failures on public routing servers are common.
  route <- NULL
  for (attempt in seq_len(2)) {
    route <- tryCatch(call_routing(), error = function(e) NULL)
    if (!is.null(route)) {
      break
    }
    if (attempt < 2) Sys.sleep(0.3)
  }

  if (is.null(route)) {
    cli::cli_warn(
      "Routing server ({routing_server}) did not respond; falling back to straight line."
    )
    return(straight_line())
  }

  route_coords <- sf::st_coordinates(route$geometry)
  if (is.null(route_coords) || nrow(route_coords) < 2) {
    cli::cli_warn(
      "Routing server ({routing_server}) returned an empty route; falling back to straight line."
    )
    return(straight_line())
  }

  data.frame(lng = route_coords[, 1], lat = route_coords[, 2])
}

# Convert route nodes to a stop sequence data frame
#
# @param nodes Data frame of route nodes (must include is_stop, stop_id, stop_name, speed_factor)
# @param itin_id Character string, the itinerary ID
generateStopSequenceFromNodes <- function(nodes, itin_id) {
  stop_nodes <- nodes[nodes$is_stop, ]

  if (nrow(stop_nodes) == 0) {
    return(data.frame())
  }

  stop_seq <- data.frame(
    itin_id = rep(itin_id, nrow(stop_nodes)),
    stop_id = stop_nodes$stop_id,
    stop_sequence = seq_len(nrow(stop_nodes)),
    speed_factor = stop_nodes$speed_factor,
    stop_name = stop_nodes$stop_name,
    stringsAsFactors = FALSE
  )

  stop_seq <-
    stop_seq |>
    mutate(speed_factor = replace_na(speed_factor, 1)) |>
    mutate(
      speed_factor = if_else(
        stop_sequence == max(stop_sequence),
        NA_real_,
        speed_factor
      )
    )

  stop_seq
}

# Check whether the itinerary being edited has unsaved changes
#
# @param nodes,points Current route nodes and points
# @param form List with the current itin_id, direction_id and trip_headsign
# @param baseline List with the nodes and points as they were when editing started
# @param saved List with the saved itin_id, direction_id and trip_headsign,
#   or NULL for a new itinerary
itinDraftChanged <- function(nodes, points, form, baseline, saved = NULL) {
  clean <- function(x) {
    x <- trimws(as.character(x))
    if (length(x) == 0 || is.na(x)) "" else x
  }

  # New itinerary: the ID and direction are pre-filled, so only what the user
  # drew or typed counts
  if (is.null(saved)) {
    return(nrow(nodes) > 0 || clean(form$trip_headsign) != "")
  }

  fields <- c("itin_id", "direction_id", "trip_headsign")
  form_changed <- any(vapply(
    fields,
    function(f) clean(form[[f]]) != clean(saved[[f]]),
    logical(1)
  ))

  # Row names and column types can differ without the itinerary having changed
  same <- function(a, b, cols) {
    nrow(a) == nrow(b) &&
      all(vapply(
        cols,
        function(col) isTRUE(all.equal(a[[col]], b[[col]], tolerance = 1e-12)),
        logical(1)
      ))
  }

  form_changed ||
    !same(points, baseline$points, c("lng", "lat")) ||
    !same(
      nodes,
      baseline$nodes,
      c("lng", "lat", "is_stop", "stop_id", "speed_factor")
    )
}
