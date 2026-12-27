# tests/testthat/test-itin-draft.R
# Unsaved changes detection and dialog in the routes module

# --- itinDraftChanged() ---

draft <- function() {
  list(
    points = data.frame(index = 1:3, lng = c(0, 1, 2), lat = c(0, 1, 0)),
    nodes = data.frame(
      node_id = 1:2,
      lng = c(0, 2),
      lat = c(0, 0),
      is_stop = c(TRUE, TRUE),
      stop_id = c("A", "B"),
      stop_name = c("A", "B"),
      speed_factor = c(1, NA),
      index = c(1L, 3L)
    )
  )
}
saved_form <- list(itin_id = "1_0_1", direction_id = 0L, trip_headsign = "East")

test_that("an untouched itinerary has no unsaved changes", {
  d <- draft()
  # The browser sends the direction as text
  form <- list(itin_id = "1_0_1", direction_id = "0", trip_headsign = "East")
  expect_false(itinDraftChanged(d$nodes, d$points, form, d, saved_form))

  # A missing headsign is shown as an empty field
  no_headsign <- modifyList(saved_form, list(trip_headsign = NA_character_))
  form$trip_headsign <- ""
  expect_false(itinDraftChanged(d$nodes, d$points, form, d, no_headsign))
})

test_that("changes to the map or the form are detected", {
  d <- draft()

  moved <- d$points
  moved$lat[2] <- 1.00001
  expect_true(itinDraftChanged(d$nodes, moved, saved_form, d, saved_form))

  fewer <- d$nodes[1, ]
  expect_true(itinDraftChanged(fewer, d$points, saved_form, d, saved_form))

  speed <- d$nodes
  speed$speed_factor[1] <- 1.2
  expect_true(itinDraftChanged(speed, d$points, saved_form, d, saved_form))

  for (change in list(
    list(itin_id = "1_0_2"),
    list(direction_id = "1"),
    list(trip_headsign = "West")
  )) {
    form <- modifyList(saved_form, change)
    expect_true(itinDraftChanged(d$nodes, d$points, form, d, saved_form))
  }
})

test_that("a new itinerary counts as changed once something is drawn or typed", {
  d <- draft()
  empty <- list(nodes = d$nodes[0, ], points = d$points[0, ])
  form <- list(itin_id = "1_0_1", direction_id = "0", trip_headsign = " ")

  expect_false(itinDraftChanged(empty$nodes, empty$points, form, empty))
  expect_true(itinDraftChanged(d$nodes[1, ], empty$points, form, empty))
  form$trip_headsign <- "East"
  expect_true(itinDraftChanged(empty$nodes, empty$points, form, empty))
})

# --- Dialog flow in routesServer() ---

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

edit_first <- list(id = "119_0_1")
form_119 <- list(
  itin_id = "119_0_1", direction_id = "0", trip_headsign = "Est"
)

test_that("an unchanged itinerary can be left without a dialog", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(itin_leave_request = list(form = form_119))
    expect_null(itin_leave_pending())
    # Still open: nothing was discarded
    expect_equal(itin_editing_id(), "119_0_1")
  })
})

test_that("Save in the dialog commits the draft", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    points <- route_points()
    points$lat[2] <- points$lat[2] + 0.001
    route_points(points)

    session$setInputs(itin_leave_request = list(form = form_119))
    expect_true(itin_leave_pending()$resume)

    session$setInputs(itin_leave_save = 1)
    itin <- ssfs()$itin
    coords <- sf::st_coordinates(itin[itin$itin_id == "119_0_1", ])
    expect_equal(unname(coords[, "Y"]), points$lat)
    expect_null(itin_editing_id())
    expect_null(itin_leave_pending())
  })
})

test_that("Discard in the dialog leaves the saved itinerary untouched", {
  with_routes_module({
    before <- ssfs()
    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(
      itin_leave_request = list(form = modifyList(
        form_119, list(trip_headsign = "Changed")
      ))
    )
    expect_false(is.null(itin_leave_pending()))

    session$setInputs(itin_leave_discard = 1)
    expect_identical(ssfs(), before)
    expect_null(itin_editing_id())
  })
})

test_that("a failed save keeps the draft open", {
  with_routes_module({
    before <- ssfs()
    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(
      itin_leave_request = list(form = modifyList(
        form_119, list(trip_headsign = "")
      ))
    )
    routes_expanded_id(NULL)
    session$setInputs(itin_leave_save = 1)

    expect_identical(ssfs(), before)
    expect_equal(itin_editing_id(), "119_0_1")
    expect_equal(routes_expanded_id(), "119")
  })
})

test_that("closing an itinerary with its own pencil does not reopen it", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(
      itin_leave_request = list(
        form = modifyList(form_119, list(trip_headsign = "Changed")),
        itin_id = "119_0_1"
      )
    )
    expect_false(itin_leave_pending()$resume)
  })
})

test_that("a collapsed form falls back to the saved values", {
  with_routes_module({
    session$setInputs(itin_list_edit_click = edit_first)
    route_points(route_points()[-2, ])
    session$setInputs(itin_leave_request = list(form = NULL))
    session$setInputs(itin_leave_save = 1)

    itin <- ssfs()$itin
    expect_equal(itin$trip_headsign[itin$itin_id == "119_0_1"], "Est")
    expect_null(itin_editing_id())
  })
})
