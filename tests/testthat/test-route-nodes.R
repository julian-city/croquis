# tests/testthat/test-route-nodes.R

# Toy route: stop A -> curve -> waypoint W -> curve -> stop B
toy_route <- function() {
  points <- data.frame(
    index = 1:7,
    lng = c(0, 0.5, 1, 2, 3, 3.5, 4),
    lat = c(0, 0.3, 0.45, 0.5, 0.45, 0.3, 0)
  )
  nodes <- data.frame(
    node_id = 1:3,
    lng = c(0, 2, 4),
    lat = c(0, 0.5, 0),
    is_stop = c(TRUE, FALSE, TRUE),
    stop_id = c("A", "", "B"),
    stop_name = c("A", "", "B"),
    speed_factor = c(1, NA, 1),
    index = c(1L, 4L, 7L),
    stringsAsFactors = FALSE
  )
  list(nodes = nodes, points = points)
}

# Node coordinates must match the shape point their index refers to
expect_nodes_on_points <- function(res) {
  expect_equal(res$points$lng[res$nodes$index], res$nodes$lng)
  expect_equal(res$points$lat[res$nodes$index], res$nodes$lat)
}

# --- Straight-line redraw (preserve_shape = FALSE) ---

test_that("free-mode move of a middle node redraws without backtracking", {
  r <- toy_route()
  res <- rerouteNodeSegments(
    r$nodes, r$points, 2, 2, 1,
    drawing_mode = "free", routing_server = "OSRM",
    preserve_shape = FALSE
  )

  # Exactly A -> W' -> B (previously A -> W' -> B -> W' -> B)
  expect_equal(res$points$lng, c(0, 2, 4))
  expect_equal(res$points$lat, c(0, 1, 0))
  expect_equal(res$points$index, 1:3)
  expect_equal(res$nodes$index, c(1L, 2L, 3L))
  expect_nodes_on_points(res)
})

test_that("preserve_shape defaults to FALSE", {
  r <- toy_route()
  res <- rerouteNodeSegments(r$nodes, r$points, 2, 2, 1, "free", "OSRM")
  expect_equal(nrow(res$points), 3)
})

# --- Elastic move (preserve_shape = TRUE) ---

test_that("elastic move keeps every point and bends towards the new position", {
  r <- toy_route()
  res <- rerouteNodeSegments(
    r$nodes, r$points, 2, 2, 1,
    drawing_mode = "free", routing_server = "OSRM",
    preserve_shape = TRUE
  )

  # Same points and indices; only coordinates change
  expect_equal(nrow(res$points), nrow(r$points))
  expect_equal(res$points$index, r$points$index)
  expect_equal(res$nodes$index, r$nodes$index)
  expect_equal(res$nodes[, c("node_id", "is_stop", "stop_id")],
               r$nodes[, c("node_id", "is_stop", "stop_id")])

  # Neighbouring stops are fixed; moved node is exactly at the new position
  expect_equal(unlist(res$points[1, c("lng", "lat")]), c(lng = 0, lat = 0))
  expect_equal(unlist(res$points[7, c("lng", "lat")]), c(lng = 4, lat = 0))
  expect_equal(unlist(res$points[4, c("lng", "lat")]), c(lng = 2, lat = 1))
  expect_nodes_on_points(res)

  # Intermediate points move by a fraction (0, 1) of the drag, growing
  # towards W on both sides
  shift <- res$points$lat - r$points$lat
  expect_true(all(shift[c(2, 3, 5, 6)] > 0 & shift[c(2, 3, 5, 6)] < 0.5))
  expect_lt(shift[2], shift[3])
  expect_gt(shift[5], shift[6])
  expect_equal(res$points$lng, r$points$lng) # vertical drag only
})

test_that("elastic move is limited by the neighbouring nodes", {
  # Add a waypoint at point 3 so that the left span is 3:4 only
  r <- toy_route()
  r$nodes <- rbind(
    r$nodes[1, ],
    data.frame(node_id = 2, lng = 1, lat = 0.45, is_stop = FALSE,
               stop_id = "", stop_name = "", speed_factor = NA_real_,
               index = 3L),
    r$nodes[2:3, ] |> transform(node_id = node_id + 1L)
  )
  res <- rerouteNodeSegments(r$nodes, r$points, 3, 2, 1, "free", "OSRM",
                             preserve_shape = TRUE)

  expect_equal(res$points[1:3, ], r$points[1:3, ], ignore_attr = TRUE)
  expect_equal(res$points$lat[4], 1)
})

test_that("elastic move of the first node drags the shape tail before it", {
  r <- toy_route()
  # First node sits on point 2; point 1 is a shape tail before it
  r$nodes$index[1] <- 2L
  r$nodes[1, c("lng", "lat")] <- r$points[2, c("lng", "lat")]

  res <- rerouteNodeSegments(r$nodes, r$points, 1, 0.5, 1.3, "free", "OSRM",
                             preserve_shape = TRUE)

  expect_equal(res$points$lat[1:2] - r$points$lat[1:2], c(1, 1))
  expect_equal(res$points[4:7, ], r$points[4:7, ], ignore_attr = TRUE)
  expect_true(res$points$lat[3] > r$points$lat[3])
  expect_nodes_on_points(res)
})

test_that("elastic move of the last node drags the shape tail after it", {
  r <- toy_route()
  # Last node sits on point 6; point 7 is a shape tail after it
  r$nodes$index[3] <- 6L
  r$nodes[3, c("lng", "lat")] <- r$points[6, c("lng", "lat")]

  res <- rerouteNodeSegments(r$nodes, r$points, 3, 3.5, -0.7, "free", "OSRM",
                             preserve_shape = TRUE)

  expect_equal(res$points$lat[6:7] - r$points$lat[6:7], c(-1, -1))
  expect_equal(res$points[1:4, ], r$points[1:4, ], ignore_attr = TRUE)
  expect_true(res$points$lat[5] < r$points$lat[5])
})

test_that("elastic move handles zero-length spans without NaN", {
  r <- toy_route()
  # Collapse the left span: points 1 to 4 all at A's position
  r$points$lng[1:4] <- 0
  r$points$lat[1:4] <- 0
  r$nodes$lng[2] <- 0
  r$nodes$lat[2] <- 0

  res <- rerouteNodeSegments(r$nodes, r$points, 2, 1, 1, "free", "OSRM",
                             preserve_shape = TRUE)

  expect_false(anyNA(res$points$lng))
  expect_false(anyNA(res$points$lat))
  expect_equal(unlist(res$points[1, c("lng", "lat")]), c(lng = 0, lat = 0))
  expect_equal(unlist(res$points[4, c("lng", "lat")]), c(lng = 1, lat = 1))
})

test_that("elastic move when a neighbour shares the moved node's point", {
  r <- toy_route()
  r$nodes$index[3] <- 4L # B mapped to the same point as W

  res <- rerouteNodeSegments(r$nodes, r$points, 2, 2, 1, "free", "OSRM",
                             preserve_shape = TRUE)

  expect_equal(res$points$lat[4], 1)
  expect_equal(res$points[5:7, ], r$points[5:7, ], ignore_attr = TRUE)
})
