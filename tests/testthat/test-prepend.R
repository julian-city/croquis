# tests/testthat/test-prepend.R
# Extending an itinerary from its start or its end in routesServer().
# Clicks are far from the line, so they are not snapped onto it.

click_west <- list(lng = -73.70, lat = 45.60)
click_further_west <- list(lng = -73.72, lat = 45.60)
click_north <- list(lng = -73.72, lat = 45.65)

lng_lat <- function(x) unlist(x[c("lng", "lat")], use.names = FALSE)

saved_coords <- function(network, itin_id) {
  unname(sf::st_coordinates(
    network$itin[network$itin$itin_id == itin_id, ]
  )[, c("X", "Y")])
}

test_that("a map click adds a waypoint at the end being extended", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    drawing_mode_reactive("free")
    before <- list(nodes = route_nodes(), points = route_points())
    n <- nrow(before$nodes)
    sequence <- current_sequence()

    session$setInputs(prepend_mode_toggle_state = TRUE)
    session$setInputs(routes_map_click = click_west)
    expect_equal(lng_lat(route_nodes()[1, ]), lng_lat(click_west))
    expect_false(route_nodes()$is_stop[1])
    expect_equal(route_nodes()$stop_id[-1], before$nodes$stop_id)
    expect_equal(route_points()$lng, c(click_west$lng, before$points$lng))

    session$setInputs(prepend_mode_toggle_state = FALSE)
    session$setInputs(routes_map_click = click_further_west)
    expect_equal(nrow(route_nodes()), n + 2)
    expect_equal(lng_lat(route_nodes()[n + 2, ]), lng_lat(click_further_west))
    expect_equal(lng_lat(route_nodes()[1, ]), lng_lat(click_west))

    # Waypoints are not part of the stop sequence
    expect_equal(current_sequence(), sequence)
  })
})

test_that("a waypoint can be prepended to a single stop", {
  with_routes_module({
    session$setInputs(itin_list_add_click = list(id = "119"))
    drawing_mode_reactive("free")
    stop_id <- ssfs()$stops$stop_id[1]
    session$setInputs(routes_map_marker_click = list(id = stop_id))
    last_marker_click_time(0)

    session$setInputs(prepend_mode_toggle_state = TRUE)
    session$setInputs(routes_map_click = click_west)
    expect_equal(route_nodes()$stop_id, c("", stop_id))
    expect_equal(route_points()$lng[1], click_west$lng)
  })
})

test_that("a prepended shape is kept through save, reopen and extend", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    drawing_mode_reactive("free")
    original <- as.matrix(route_points()[c("lng", "lat")])
    stop_ids <- route_nodes()$stop_id
    new_stop <- setdiff(ssfs()$stops$stop_id, stop_ids)[1]
    stop_xy <- unname(sf::st_coordinates(
      ssfs()$stops[ssfs()$stops$stop_id == new_stop, ]
    )[1, ])

    # Waypoint, then stop, then a waypoint past the new first stop
    session$setInputs(prepend_mode_toggle_state = TRUE)
    session$setInputs(routes_map_click = click_west)
    session$setInputs(routes_map_marker_click = list(id = new_stop))
    last_marker_click_time(0)
    session$setInputs(routes_map_click = click_further_west)
    expect_equal(current_sequence()$stop_id, c(new_stop, stop_ids))

    save <- list(
      itin_id = "119_0_1", direction_id = "0", trip_headsign = "Est"
    )
    session$setInputs(itin_list_save_data = save)
    expected <- unname(rbind(
      lng_lat(click_further_west), stop_xy, lng_lat(click_west), original
    ))
    expect_equal(saved_coords(ssfs(), "119_0_1"), expected)
    stop_seq <- ssfs()$stop_seq[ssfs()$stop_seq$itin_id == "119_0_1", ]
    expect_equal(stop_seq$stop_id, c(new_stop, stop_ids))

    # Reopened: the line now starts before the first stop
    session$setInputs(itin_list_edit_click = edit_first)
    drawing_mode_reactive("free")
    expect_gt(route_nodes()$index[1], 1)
    session$setInputs(prepend_mode_toggle_state = TRUE)
    session$setInputs(routes_map_click = click_north)
    session$setInputs(itin_list_save_data = c(save, again = TRUE))
    expect_equal(
      saved_coords(ssfs(), "119_0_1"),
      unname(rbind(lng_lat(click_north), expected))
    )
  })
})

test_that("Backspace removes the node at the end being extended", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    stop_ids <- route_nodes()$stop_id
    n <- length(stop_ids)

    session$setInputs(backspace_pressed = 1)
    expect_equal(route_nodes()$stop_id, stop_ids[-n])

    session$setInputs(prepend_mode_toggle_state = TRUE)
    session$setInputs(backspace_pressed = 2)
    expect_equal(route_nodes()$stop_id, stop_ids[-c(1, n)])
    expect_equal(current_sequence()$stop_id, stop_ids[-c(1, n)])
  })
})

test_that("Backspace can remove the only node", {
  with_routes_module({
    session$setInputs(itin_list_add_click = list(id = "119"))
    for (prepend in c(FALSE, TRUE)) {
      session$setInputs(prepend_mode_toggle_state = prepend)
      session$setInputs(
        routes_map_marker_click = list(id = ssfs()$stops$stop_id[1])
      )
      expect_equal(nrow(route_nodes()), 1)
      session$setInputs(backspace_pressed = as.numeric(prepend))
      expect_equal(nrow(route_nodes()), 0)
      expect_equal(nrow(route_points()), 0)
    }
  })
})

test_that("a waypoint can be inserted before the first stop", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    points <- route_points()
    n <- nrow(route_nodes())
    # Make the line start west of the first stop
    route_points(rbind(
      data.frame(index = 1, lng = points$lng[1] - 0.06, lat = points$lat[1]),
      transform(points, index = index + 1)
    ))
    route_nodes(transform(route_nodes(), index = index + 1))

    for (offset in c(0.02, 0.04)) {
      session$setInputs(routes_map_click = list(
        lng = points$lng[1] - offset, lat = points$lat[1]
      ))
    }
    expect_equal(route_nodes()$node_id, seq_len(n + 2))
    expect_equal(route_nodes()$index[1:3], 2:4)
    expect_equal(route_nodes()$is_stop[1:3], c(FALSE, FALSE, TRUE))
  })
})
