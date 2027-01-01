# tests/testthat/test-route-visibility.R
# Hiding routes from the map of the routes module

toggle <- function(route_id) list(id = route_id, ts = runif(1))
set_all <- function(visible) list(visible = visible, ts = runif(1))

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

test_that("the eye icon hides a route and shows it again", {
  with_routes_module({
    expect_length(hidden_route_ids(), 0)

    session$setInputs(route_list_toggle_visibility = toggle("119"))
    expect_equal(hidden_route_ids(), "119")
    # Neither expanded nor changed
    expect_null(routes_expanded_id())
    expect_equal(ssfs()$routes$route_id, croquis::mileend$routes$route_id)

    other <- setdiff(ssfs()$routes$route_id, "119")[1]
    session$setInputs(route_list_toggle_visibility = toggle(other))
    expect_setequal(hidden_route_ids(), c("119", other))

    session$setInputs(route_list_toggle_visibility = toggle("119"))
    expect_equal(hidden_route_ids(), other)
  })
})

test_that("all routes can be hidden and shown", {
  with_routes_module({
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    session$setInputs(route_list_set_all_visible = set_all(FALSE))
    expect_setequal(hidden_route_ids(), ssfs()$routes$route_id)

    # From there, a single route can be shown
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    expect_false("119" %in% hidden_route_ids())
    expect_length(hidden_route_ids(), nrow(ssfs()$routes) - 1)

    session$setInputs(route_list_set_all_visible = set_all(TRUE))
    expect_length(hidden_route_ids(), 0)
  })
})

test_that("hiding a route does not rebuild the list", {
  with_routes_module({
    invisible(output$route_list_ui)
    before <- output$route_list_ui$html
    expect_no_match(before, "route-hidden")

    session$setInputs(route_list_toggle_visibility = toggle("119"))
    expect_equal(output$route_list_ui$html, before)

    # The next rebuild has the right icons
    session$setInputs(route_list_toggle_expand = toggle("119"))
    expect_match(
      output$route_list_ui$html,
      'route-list-row expanded route-hidden" data-route-id="119"'
    )
  })
})

test_that("a hidden route stays hidden when its id changes", {
  with_routes_module({
    route <- ssfs()$routes[ssfs()$routes$route_id == "119", ]
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    session$setInputs(route_list_edit_click = list(id = "119"))
    session$setInputs(
      route_list_save_data = route_form(route, route_id = "119X")
    )
    expect_true("119X" %in% ssfs()$routes$route_id)
    expect_equal(hidden_route_ids(), "119X")

    # A visible route stays visible
    route <- ssfs()$routes[ssfs()$routes$route_id != "119X", ][1, ]
    session$setInputs(route_list_edit_click = list(id = route$route_id))
    session$setInputs(route_list_save_data = route_form(route, route_id = "Y"))
    expect_true("Y" %in% ssfs()$routes$route_id)
    expect_equal(hidden_route_ids(), "119X")
  })
})

test_that("new routes are visible, even with the id of a deleted one", {
  with_routes_module({
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    session$setInputs(route_list_copy_click = list(id = "119"))
    expect_true("119b" %in% ssfs()$routes$route_id)
    expect_equal(hidden_route_ids(), "119")

    # A route can only be deleted once it has no itineraries
    network <- ssfs()
    network$itin <- network$itin[network$itin$route_id != "119", ]
    ssfs(network)
    session$setInputs(route_list_delete_click = list(id = "119"))
    expect_false("119" %in% ssfs()$routes$route_id)
    expect_length(hidden_route_ids(), 0)
  })
})

test_that("saving an itinerary shows its route, cancelling does not", {
  with_routes_module({
    session$setInputs(route_list_set_all_visible = set_all(FALSE))
    all_ids <- ssfs()$routes$route_id

    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(itin_list_cancel_click = 1)
    expect_setequal(hidden_route_ids(), all_ids)

    session$setInputs(itin_list_edit_click = edit_first)
    session$setInputs(
      itin_list_save_data = list(
        itin_id = "119_0_1",
        direction_id = "0",
        trip_headsign = "Edited"
      )
    )
    expect_setequal(hidden_route_ids(), setdiff(all_ids, "119"))
  })
})

test_that("saving a new itinerary shows its route", {
  with_routes_module({
    session$setInputs(route_list_toggle_visibility = toggle("119"))
    session$setInputs(itin_list_add_click = list(id = "119"))
    drawing_mode_reactive("free")
    for (stop_id in ssfs()$stops$stop_id[1:2]) {
      session$setInputs(routes_map_marker_click = list(id = stop_id))
    }
    session$setInputs(
      itin_list_save_data = list(
        itin_id = "119_0_99",
        direction_id = "0",
        trip_headsign = "New"
      )
    )
    expect_true("119_0_99" %in% ssfs()$itin$itin_id)
    expect_length(hidden_route_ids(), 0)
  })
})

test_that("all routes are visible after loading another network", {
  with_routes_module({
    session$setInputs(route_list_set_all_visible = set_all(FALSE))
    map_center(list(lng = 0, lat = 0))
    session$flushReact()
    expect_length(hidden_route_ids(), 0)
  })
})

test_that("route rows carry the hidden state and a translated tooltip", {
  route <- croquis::mileend$routes[1, ]
  shown <- as.character(build_route_row(route, FALSE))
  hidden <- as.character(build_route_row(route, FALSE, TRUE, lang = "fr"))

  expect_match(shown, 'class="route-list-row"', fixed = TRUE)
  expect_match(hidden, 'class="route-list-row route-hidden"', fixed = TRUE)
  expect_match(hidden, "Afficher / masquer sur la carte", fixed = TRUE)
  # The click must not reach the row, which would expand the route
  expect_match(
    shown,
    "event.stopPropagation(); toggleRouteVisibility",
    fixed = TRUE
  )
})

test_that("each route has its own map group", {
  expect_equal(routeGroup(c("1", "nodes")), c("routes/1", "routes/nodes"))
  expect_equal(routeGroup(character(0)), character(0))
})
