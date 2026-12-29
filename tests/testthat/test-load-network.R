# tests/testthat/test-load-network.R
# Load Network panel: choosing the routes of a GTFS, .rds files and samples

quiet <- function(expr) suppressWarnings(suppressMessages(expr))

metro_gtfs <- quiet(ssfs_to_gtfs(stm_metro))

# Write a GTFS to a .zip and return it as a Shiny file input value
as_upload <- function(gtfs, name = "feed.zip") {
  path <- tempfile(fileext = ".zip")
  quiet(gtfstools::write_gtfs(gtfs, path))
  list(name = name, datapath = path)
}

metro_upload <- as_upload(metro_gtfs)

# Give a route a service that ended long before the rest of the feed
expire_route <- function(gtfs, route_id) {
  rows <- gtfs$trips$route_id == route_id
  gtfs$trips$service_id[rows] <- paste0(gtfs$trips$service_id[rows], "_old")
  old <- as.data.frame(gtfs$calendar)
  old$service_id <- paste0(old$service_id, "_old")
  old$end_date <- old$start_date + 30
  gtfs$calendar <- data.table::as.data.table(
    rbind(as.data.frame(gtfs$calendar), old)
  )
  gtfs
}

# Run expr in the module. Notifications are collected in `notifications`, and
# what is passed to on_feed_info in `feed_infos`.
with_load_module <- function(expr) {
  notifications <- character()
  feed_infos <- list()
  local_mocked_bindings(
    showNotification = function(ui, ...) {
      notifications <<- c(notifications, ui)
    }
  )
  shiny::testServer(
    loadNetworkServer,
    args = list(
      ssfs = shiny::reactiveVal("previous network"),
      map_center = shiny::reactiveVal(NULL),
      routing_server = shiny::reactiveVal("OSRM"),
      gtfs_workers = shiny::reactiveVal(1L),
      gtfs_max_date = shiny::reactiveVal(NULL),
      on_feed_info = function(x) feed_infos[[length(feed_infos) + 1]] <<- x,
      lang = shiny::reactiveVal("en")
    ),
    expr = {{ expr }}
  )
  list(notifications = notifications, feed_infos = feed_infos)
}

# --- GTFS ---

test_that("only the chosen routes of a GTFS are imported", {
  res <- quiet(with_load_module({
    session$setInputs(gtfs_file = metro_upload)
    # Uploading only offers the choice
    expect_equal(gtfs_pending()$routes$route_id, c("1", "2", "4", "5"))
    expect_equal(ssfs(), "previous network")

    session$setInputs(gtfs_routes = c("4", "5"))
    expect_match(output$gtfs_routes_count$html, "2 of 4 routes selected")

    session$setInputs(gtfs_import = 1)
    expect_setequal(ssfs()$routes$route_id, c("4", "5"))
    expect_setequal(ssfs()$itin$route_id, c("4", "5"))
    expect_true("stop_name" %in% names(ssfs()$stop_seq))
    expect_equal(map_center()$lat, 45.5, tolerance = 0.01)
    expect_null(gtfs_pending())
  }))
  expect_equal(res$notifications, "GTFS loaded successfully")
  expect_length(res$feed_infos, 0)
})

test_that("cancelling, or importing nothing, keeps the previous network", {
  quiet(with_load_module({
    session$setInputs(gtfs_file = metro_upload, gtfs_routes = NULL)
    session$setInputs(gtfs_import = 1)
    expect_equal(ssfs(), "previous network")
    expect_false(is.null(gtfs_pending()))

    session$setInputs(gtfs_cancel = 1)
    expect_null(gtfs_pending())
    expect_equal(ssfs(), "previous network")
  }))
})

test_that("feed_info is passed on only when asked for", {
  gtfs <- metro_gtfs
  gtfs$feed_info <- data.table::data.table(
    feed_publisher_name = "Test publisher",
    feed_publisher_url = "https://example.com",
    feed_lang = "en"
  )
  upload <- as_upload(gtfs)

  for (wanted in c(TRUE, FALSE)) {
    res <- quiet(with_load_module({
      session$setInputs(gtfs_file = upload)
      session$setInputs(
        gtfs_routes = "4", gtfs_feed_info = wanted, gtfs_import = 1
      )
    }))
    expect_length(res$feed_infos, as.integer(wanted))
  }
  dialog <- function(has_feed_info) {
    as.character(build_route_import_dialog(
      shiny::NS("load"), "feed.zip", stm_metro$routes, has_feed_info, "en"
    ))
  }
  expect_match(dialog(TRUE), "load-gtfs_feed_info", fixed = TRUE)
  expect_no_match(dialog(FALSE), "load-gtfs_feed_info", fixed = TRUE)
})

test_that("routes without service are reported", {
  upload <- as_upload(expire_route(metro_gtfs, "1"))

  res <- quiet(with_load_module({
    session$setInputs(gtfs_file = upload, gtfs_routes = "1")
    session$setInputs(gtfs_import = 1)
    expect_equal(ssfs(), "previous network")
  }))
  expect_match(res$notifications, "have no service in the week")

  res <- quiet(with_load_module({
    session$setInputs(gtfs_file = upload, gtfs_routes = c("1", "4"))
    session$setInputs(gtfs_import = 1)
    expect_equal(unique(ssfs()$itin$route_id), "4")
  }))
  expect_match(res$notifications[2], "without itineraries: 1$")
})

test_that("files that cannot be imported are refused", {
  text_file <- tempfile(fileext = ".zip")
  writeLines("not a zip", text_file)
  incomplete <- metro_gtfs
  incomplete$agency <- NULL
  extended <- metro_gtfs
  extended$routes$route_type <- 700L

  cases <- list(
    "is not a .zip file" = list(name = "a.csv", datapath = text_file),
    "could not be opened" = list(name = "a.zip", datapath = text_file),
    "Missing required files: agency.txt" = as_upload(incomplete),
    "has no routes that Croquis can import" = as_upload(extended)
  )
  for (message in names(cases)) {
    res <- quiet(with_load_module({
      session$setInputs(gtfs_file = cases[[message]])
      expect_null(gtfs_pending())
      expect_equal(ssfs(), "previous network")
    }))
    expect_length(res$notifications, 1)
    expect_match(res$notifications, message, fixed = TRUE)
  }
})

# --- Saved croquis and samples ---

test_that("a saved croquis loads, and an invalid file does not", {
  saved <- tempfile(fileext = ".rds")
  saveRDS(ligne_jaune, saved)
  invalid <- tempfile(fileext = ".rds")
  saveRDS(list(a = 1), invalid)

  res <- quiet(with_load_module({
    session$setInputs(ssfs_file = list(name = "a.rds", datapath = invalid))
    expect_equal(ssfs(), "previous network")

    session$setInputs(ssfs_file = list(name = "b.rds", datapath = saved))
    expect_equal(ssfs()$routes, ligne_jaune$routes)
  }))
  expect_match(res$notifications[1], "Error loading file")
  expect_equal(res$notifications[2], "Transit system loaded successfully")
})

test_that("every sample network loads", {
  res <- quiet(with_load_module({
    for (dataset in names(SAMPLE_NETWORKS)) {
      do.call(session$setInputs, setNames(list(1), paste0("sample_", dataset)))
      expect_equal(
        ssfs()$routes,
        getExportedValue("croquis", dataset)$routes
      )
      expect_false(is.null(map_center()))
    }
  }))
  expect_length(res$notifications, length(SAMPLE_NETWORKS))
})
