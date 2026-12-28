test_that("addBaseMaps() adds the vector basemap and the layers control", {
  map <- addBaseMaps(leaflet::leaflet(), position = "bottomright")
  calls <- map$x$calls
  methods <- vapply(calls, `[[`, character(1), "method")

  # The basemap must exist before the control that lists it
  expect_equal(methods[1], "addVectorBaseMap")
  control <- calls[[which(methods == "addLayersControl")]]
  expect_equal(control$args[[1]], c("Positron", "Satellite", "OSM"))
  expect_equal(control$args[[3]]$position, "bottomright")
})

test_that("addBaseMaps() attaches the libraries of the vector basemap", {
  deps <- addBaseMaps(leaflet::leaflet())$dependencies
  names <- vapply(deps, `[[`, character(1), "name")
  expected <- c("maplibre-gl", "maplibre-gl-leaflet", "croquis-basemap")

  # Each script relies on the previous one
  expect_equal(names[names %in% expected], expected)
  for (dep in deps[names %in% expected]) {
    expect_true(file.exists(file.path(dep$src$file, dep$script)))
  }
})
