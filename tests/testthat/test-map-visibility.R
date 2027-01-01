# tests/testthat/test-map-visibility.R
# Hiding routes and itineraries from the map of the routes module

toggle <- function(id) list(id = id, ts = runif(1))
set_all <- function(visible) list(visible = visible, ts = runif(1))

# In the Mile End example, route 480 has three itineraries and 119 has two
itins_480 <- c("480_0_1", "480_0_2", "480_1_1")
itins_119 <- c("119_0_1", "119_1_1")

route_form <- function(route, ...) {
  modifyList(
    list(
      route_id = route$route_id,
      agency_id = route$agency_id,
      short_name = route$route_short_name,
      long_name = route$route_long_name,
      route_type = as.character(route$route_type),
      route_color = "#000000",
      route_text_color = "#FFFFFF"
    ),
    list(...)
  )
}

itin_form <- function(itin_id) {
  list(itin_id = itin_id, direction_id = "0", trip_headsign = "Saved")
}

# ---- State of a route ----

test_that("the state of a route follows its itineraries", {
  itin <- data.frame(
    itin_id = c("a1", "a2", "b1", "c1", "c2"),
    route_id = c("a", "a", "b", "c", "c")
  )
  expect_equal(
    routeMapState(itin, c("a1", "b1")),
    c(a = "partial", b = "hidden", c = "shown")
  )
  expect_equal(unique(routeMapState(itin, character(0))), "shown")
  expect_equal(unique(routeMapState(itin, itin$itin_id)), "hidden")
  expect_length(routeMapState(itin[0, ], character(0)), 0)
})

test_that("each itinerary has its own map group", {
  expect_equal(itinGroup(c("1_0_1", "x")), c("itin/1_0_1", "itin/x"))
  expect_equal(itinGroup(character(0)), character(0))
})

# ---- Eye icons ----

test_that("the eye icon of an itinerary only hides that one", {
  with_routes_module({
    before <- ssfs()
    state <- function() {
      routeMapState(ssfs()$itin, hidden_itin_ids())[["480"]]
    }
    expect_length(hidden_itin_ids(), 0)

    session$setInputs(itin_list_toggle_visibility = toggle("480_0_1"))
    expect_equal(hidden_itin_ids(), "480_0_1")
    expect_equal(state(), "partial")

    for (id in itins_480[-1]) {
      session$setInputs(itin_list_toggle_visibility = toggle(id))
    }
    expect_equal(state(), "hidden")

    session$setInputs(itin_list_toggle_visibility = toggle("480_0_1"))
    expect_setequal(hidden_itin_ids(), itins_480[-1])

    # Neither the network nor the selection changed
    expect_identical(ssfs(), before)
    expect_length(highlighted_itin_ids(), 0)
  })
})

test_that("the eye icon of a route hides or shows all its itineraries", {
  with_routes_module({
    session$setInputs(route_list_toggle_visibility = toggle("480"))
    expect_setequal(hidden_itin_ids(), itins_480)
    # Not expanded
    expect_null(routes_expanded_id())

    session$setInputs(route_list_toggle_visibility = toggle("119"))
    expect_setequal(hidden_itin_ids(), c(itins_480, itins_119))

    session$setInputs(route_list_toggle_visibility = toggle("480"))
    expect_setequal(hidden_itin_ids(), itins_119)

    # Partly hidden: the first click shows everything
    session$setInputs(itin_list_toggle_visibility = toggle("480_0_2"))
    session$setInputs(route_list_toggle_visibility = toggle("480"))
    expect_setequal(hidden_itin_ids(), itins_119)
  })
})

test_that("everything can be hidden, then a single itinerary shown", {
  with_routes_module({
    all_ids <- ssfs()$itin$itin_id
    session$setInputs(itin_list_toggle_visibility = toggle("480_0_1"))
    session$setInputs(route_list_set_all_visible = set_all(FALSE))
    expect_setequal(hidden_itin_ids(), all_ids)

    session$setInputs(itin_list_toggle_visibility = toggle("480_0_1"))
    expect_setequal(hidden_itin_ids(), setdiff(all_ids, "480_0_1"))

    session$setInputs(route_list_set_all_visible = set_all(TRUE))
    expect_length(hidden_itin_ids(), 0)
  })
})

test_that("hiding does not rebuild the list", {
  with_routes_module({
    session$setInputs(route_list_toggle_expand = toggle("480"))
    before <- output$route_list_ui$html
    expect_no_match(before, "map-hidden|map-partial")

    session$setInputs(itin_list_toggle_visibility = toggle("480_0_1"))
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    expect_equal(output$route_list_ui$html, before)

    # The next rebuild has the right icons
    session$setInputs(itin_list_edit_click = list(id = "480_0_2"))
    after <- output$route_list_ui$html
    expect_match(after, 'expanded map-partial" data-route-id="480"')
    expect_match(after, 'route-list-row map-hidden" data-route-id="119"')
    expect_match(after, 'itin-list-row map-hidden" data-itin-id="480_0_1"')
    expect_match(after, 'itin-list-row" data-itin-id="480_1_1"')
  })
})

# ---- Changes to the network ----

test_that("a hidden route stays hidden when its id changes", {
  with_routes_module({
    route <- ssfs()$routes[ssfs()$routes$route_id == "119", ]
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    session$setInputs(route_list_edit_click = list(id = "119"))
    session$setInputs(
      route_list_save_data = route_form(route, route_id = "119X")
    )
    states <- routeMapState(ssfs()$itin, hidden_itin_ids())
    expect_equal(states[["119X"]], "hidden")
    expect_equal(sum(states == "hidden"), 1)
  })
})

test_that("copies are visible", {
  with_routes_module({
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    session$setInputs(route_list_copy_click = list(id = "119"))
    session$setInputs(itin_list_copy_click = list(id = "119_0_1"))
    expect_true(all(c("119b_0_1", "119_0_2") %in% ssfs()$itin$itin_id))
    expect_setequal(hidden_itin_ids(), itins_119)
  })
})

test_that("a new itinerary is visible, even with the id of a hidden one", {
  with_routes_module({
    # Deleted
    session$setInputs(itin_list_toggle_visibility = toggle("480_0_2"))
    session$setInputs(itin_list_delete_click = list(id = "480_0_2"))
    expect_length(hidden_itin_ids(), 0)
    session$setInputs(itin_list_copy_click = list(id = "480_0_1"))
    expect_true("480_0_2" %in% ssfs()$itin$itin_id)
    expect_length(hidden_itin_ids(), 0)

    # Undone
    before <- ssfs()
    session$setInputs(itin_list_copy_click = list(id = "480_0_1"))
    session$setInputs(itin_list_toggle_visibility = toggle("480_0_3"))
    session$setInputs(itin_list_toggle_visibility = toggle("480_1_1"))
    ssfs(before)
    session$flushReact()
    expect_equal(hidden_itin_ids(), "480_1_1")
  })
})

test_that("saving an itinerary shows only that one, cancelling does not", {
  with_routes_module({
    session$setInputs(route_list_set_all_visible = set_all(FALSE))
    all_ids <- ssfs()$itin$itin_id

    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(itin_list_cancel_click = 1)
    expect_setequal(hidden_itin_ids(), all_ids)

    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(itin_list_save_data = itin_form("119_0_1"))
    expect_setequal(hidden_itin_ids(), setdiff(all_ids, "119_0_1"))

    # Also when its id changes
    session$setInputs(itin_list_edit_click = list(id = "119_1_1"))
    session$setInputs(itin_list_save_data = itin_form("renamed"))
    expect_true("renamed" %in% ssfs()$itin$itin_id)
    expect_setequal(hidden_itin_ids(), setdiff(all_ids, itins_119))
  })
})

test_that("a new itinerary of a hidden route is visible", {
  with_routes_module({
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    session$setInputs(itin_list_add_click = list(id = "119"))
    drawing_mode_reactive("free")
    for (stop_id in ssfs()$stops$stop_id[1:2]) {
      session$setInputs(routes_map_marker_click = list(id = stop_id))
    }
    session$setInputs(itin_list_save_data = itin_form("119_0_99"))
    expect_true("119_0_99" %in% ssfs()$itin$itin_id)
    expect_setequal(hidden_itin_ids(), itins_119)
  })
})

test_that("everything is visible after loading another network", {
  with_routes_module({
    session$setInputs(route_list_set_all_visible = set_all(FALSE))
    map_center(list(lng = 0, lat = 0))
    session$flushReact()
    expect_length(hidden_itin_ids(), 0)
  })
})

# ---- Rows of the list ----

test_that("route rows carry the state and a translated tooltip", {
  route <- croquis::mileend$routes[1, ]
  row <- function(...) as.character(build_route_row(route, FALSE, ...))

  expect_match(row(), 'class="route-list-row"', fixed = TRUE)
  expect_match(row("hidden"), 'class="route-list-row map-hidden"', fixed = TRUE)
  expect_match(row("partial"), "route-list-row map-partial", fixed = TRUE)
  expect_match(row(lang = "fr"), "Afficher / masquer sur la carte", fixed = TRUE)
  # The click must not reach the row, which would expand the route
  expect_match(
    row(),
    "event.stopPropagation(); toggleRouteVisibility",
    fixed = TRUE
  )
})

test_that("a route without itineraries has no eye icon", {
  with_routes_module({
    network <- ssfs()
    network$itin <- network$itin[network$itin$route_id != "119", ]
    ssfs(network)
    session$flushReact()
    html <- output$route_list_ui$html
    expect_match(html, 'data-route-id="119"')
    expect_no_match(html, "toggleRouteVisibility\\(&#39;119&#39;\\)")
    expect_match(html, "toggleRouteVisibility\\(&#39;480&#39;\\)")
  })
})

test_that("itinerary rows have an eye icon, except while being edited", {
  itin <- sf::st_drop_geometry(croquis::mileend$itin[1, ])
  row <- function(...) as.character(build_itin_row(itin, ...))

  expect_match(
    row(is_active = FALSE),
    "event.stopPropagation(); toggleItinVisibility",
    fixed = TRUE
  )
  expect_match(row(FALSE, is_hidden = TRUE), "itin-list-row map-hidden")

  editing <- row(is_active = TRUE, is_hidden = TRUE)
  expect_match(editing, 'class="itin-list-row active-itin"', fixed = TRUE)
  # Without data-itin-id, the browser does not dim it either
  expect_no_match(editing, "toggleItinVisibility|map-hidden|data-itin-id")
})
