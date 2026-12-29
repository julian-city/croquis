# tests/testthat/test-gtfs-routes.R
# Routes of a GTFS: table built by gtfs_route_info() and conversion of a subset

quiet <- function(expr) suppressWarnings(suppressMessages(expr))

jaune_gtfs <- quiet(ssfs_to_gtfs(ligne_jaune))

routes_only <- function(...) list(routes = data.table::data.table(...))

test_that("gtfs_route_info() matches the routes table of the conversion", {
  gtfs <- quiet(ssfs_to_gtfs(stm_metro))
  result <- quiet(gtfs_to_ssfs(gtfs, routes = c("4", "5")))
  expect_equal(
    as.data.frame(gtfs_route_info(gtfs, c("4", "5"))),
    result$routes
  )
})

test_that("missing columns are filled in", {
  info <- gtfs_route_info(routes_only(route_id = c("a", "b"), route_type = c(3, 1)))
  expect_equal(info$agency_id, c("1", "1"))
  expect_equal(info$route_short_name, c("a", "b"))
  expect_equal(info$route_long_name, c("a", "b"))
  expect_equal(info$route_color, c("92C5DE", "2166AC"))
  expect_equal(info$route_text_color, c("000000", "F7F7F7"))
})

test_that("blank or malformed colours fall back to those of the route type", {
  info <- gtfs_route_info(routes_only(
    route_id = c("a", "b", "c"),
    agency_id = "x",
    route_short_name = c("10", "", "30"),
    route_long_name = c("", "Expo Line", "Main"),
    route_type = 3L,
    route_color = c("", "#FF0000", "not a colour"),
    route_text_color = c("", "FFFFFF", "")
  ))
  expect_equal(info$route_color, c("92C5DE", "FF0000", "92C5DE"))
  expect_equal(info$route_text_color, c("000000", "FFFFFF", "000000"))
  expect_equal(info$route_short_name, c("10", "", "30"))
})

test_that("a GTFS without agency_id in routes keeps its agency", {
  gtfs <- jaune_gtfs
  gtfs$routes <- gtfs$routes |> dplyr::select(-agency_id)
  result <- quiet(gtfs_to_ssfs(gtfs))
  expect_equal(result$agency$agency_id, "1")
  expect_equal(result$routes$agency_id, "1")
})

test_that("a GTFS with a frequencies table can be converted", {
  gtfs <- jaune_gtfs
  gtfs$frequencies <- data.table::data.table(
    trip_id = gtfs$trips$trip_id[1],
    start_time = "06:00:00",
    end_time = "07:00:00",
    headway_secs = 600L
  )
  path <- tempfile(fileext = ".zip")
  quiet(gtfstools::write_gtfs(gtfs, path))
  result <- quiet(gtfs_to_ssfs(gtfstools::read_gtfs(path)))
  expect_equal(nrow(result$itin), nrow(ligne_jaune$itin))
})

test_that("converting routes without service gives a clear error", {
  # Unknown routes have no trips either
  expect_error(
    quiet(gtfs_to_ssfs(jaune_gtfs, routes = "unknown")),
    class = "croquis_no_service"
  )
})
