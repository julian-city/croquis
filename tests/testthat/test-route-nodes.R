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

# --- Extending the route from either end ---

# Same route travelled in the opposite direction
reverse_route <- function(r) {
  n_pts <- nrow(r$points)
  points <- r$points[n_pts:1, ]
  points$index <- seq_len(n_pts)
  nodes <- r$nodes[nrow(r$nodes):1, ]
  nodes$index <- n_pts + 1L - nodes$index
  nodes$node_id <- seq_len(nrow(nodes))
  list(nodes = nodes, points = points)
}

expect_valid_route <- function(res) {
  expect_equal(res$points$index, seq_len(nrow(res$points)))
  expect_equal(res$nodes$node_id, seq_len(nrow(res$nodes)))
  expect_false(is.unsorted(res$nodes$index))
  expect_nodes_on_points(res)
}

test_that("a waypoint can be added at either end", {
  r <- toy_route()

  at_end <- extendRoute(r$nodes, r$points, 6, 1, "end", "free", "OSRM")
  expect_valid_route(at_end)
  expect_equal(at_end$points$lng, c(r$points$lng, 6))
  expect_equal(at_end$nodes$stop_id, c("A", "", "B", ""))
  expect_false(at_end$nodes$is_stop[4])

  at_start <- extendRoute(r$nodes, r$points, -2, 1, "start", "free", "OSRM")
  expect_valid_route(at_start)
  expect_equal(at_start$points$lng, c(-2, r$points$lng))
  expect_equal(at_start$nodes$stop_id, c("", "A", "", "B"))
  expect_false(at_start$nodes$is_stop[1])
})

test_that("a stop can be added at either end", {
  r <- toy_route()
  stop <- data.frame(stop_id = "C", stop_name = "Stop C")

  for (at in c("start", "end")) {
    res <- extendRoute(r$nodes, r$points, 9, 9, at, "free", "OSRM", stop)
    expect_valid_route(res)
    added <- res$nodes[if (at == "start") 1 else 4, ]
    expect_true(added$is_stop)
    expect_equal(added$stop_id, "C")
    expect_equal(added$stop_name, "Stop C")
    expect_equal(added$speed_factor, 1)
  }
})

test_that("a route with a single node can be extended from either end", {
  r <- toy_route()
  nodes <- r$nodes[1, ]
  points <- r$points[1, ]

  res <- extendRoute(nodes, points, 1, 1, "start", "free", "OSRM")
  expect_valid_route(res)
  expect_equal(res$nodes$stop_id, c("", "A"))

  res <- extendRoute(nodes, points, 1, 1, "end", "free", "OSRM")
  expect_valid_route(res)
  expect_equal(res$nodes$stop_id, c("A", ""))
})

test_that("extending the start mirrors extending the end", {
  # Routing stand-in: same path in both directions, with intermediate points
  local_mocked_bindings(
    generateRouteSegment = function(from_point, to_point, ...) {
      data.frame(
        lng = seq(from_point[1], to_point[1], length.out = 4),
        lat = seq(from_point[2], to_point[2], length.out = 4)
      )
    }
  )
  r <- toy_route()
  rev_r <- reverse_route(r)

  # With and without a part of the line past the last (or first) stop
  for (tail in c(FALSE, TRUE)) {
    if (tail) {
      r$nodes <- r$nodes[1:2, ]
      rev_r <- reverse_route(r)
    }
    at_end <- extendRoute(r$nodes, r$points, 6, 1, "end", "network", "OSRM")
    at_start <- extendRoute(
      rev_r$nodes, rev_r$points, 6, 1, "start", "network", "OSRM"
    )
    expect_valid_route(at_end)
    expect_valid_route(at_start)
    expect_equal(reverse_route(at_start), at_end, ignore_attr = TRUE)
  }
})

test_that("segments are routed in the direction of travel", {
  calls <- list()
  local_mocked_bindings(
    generateRouteSegment = function(from_point, to_point, drawing_mode,
                                    routing_server) {
      calls[[length(calls) + 1]] <<- list(
        from_point, to_point, drawing_mode, routing_server
      )
      data.frame(
        lng = c(from_point[1], 50, 51, to_point[1]),
        lat = c(from_point[2], 50, 51, to_point[2])
      )
    }
  )
  r <- toy_route()

  res <- extendRoute(r$nodes, r$points, -2, 1, "start", "network", "Valhalla")
  expect_equal(calls[[1]], list(c(-2, 1), c(0, 0), "network", "Valhalla"))
  expect_equal(res$points$lng, c(-2, 50, 51, r$points$lng))

  res <- extendRoute(r$nodes, r$points, 6, 1, "end", "network", "Valhalla")
  expect_equal(calls[[2]], list(c(4, 0), c(6, 1), "network", "Valhalla"))
  expect_equal(res$points$lng, c(r$points$lng, 50, 51, 6))
})

test_that("the line past the first or last stop is kept when extending", {
  r <- toy_route()
  # W is the only stop: the line continues past it on both sides
  r$nodes <- r$nodes[2, ]

  at_start <- extendRoute(r$nodes, r$points, -2, 1, "start", "free", "OSRM")
  expect_valid_route(at_start)
  expect_equal(at_start$points$lng, c(-2, r$points$lng))
  # New node, tip of the existing line, W
  expect_equal(at_start$nodes$index, c(1, 2, 5))

  at_end <- extendRoute(r$nodes, r$points, 6, 1, "end", "free", "OSRM")
  expect_valid_route(at_end)
  expect_equal(at_end$points$lng, c(r$points$lng, 6))
  expect_equal(at_end$nodes$index, c(4, 7, 8))

  # Removing the new node gives the existing line back
  expect_equal(
    removeEndNode(at_start$nodes, at_start$points, "start")$points,
    r$points
  )
  expect_equal(
    removeEndNode(at_end$nodes, at_end$points, "end")$points,
    r$points
  )
})

# --- Removing a node at either end ---

test_that("removing an end node trims the line to the next node", {
  r <- toy_route()

  res <- removeEndNode(r$nodes, r$points, "start")
  expect_valid_route(res)
  expect_equal(res$points$lng, r$points$lng[4:7])
  expect_equal(res$nodes$stop_id, c("", "B"))

  res <- removeEndNode(r$nodes, r$points, "end")
  expect_valid_route(res)
  expect_equal(res$points$lng, r$points$lng[1:4])
  expect_equal(res$nodes$stop_id, c("A", ""))
})

test_that("removing the only node empties the route", {
  r <- toy_route()
  for (at in c("start", "end")) {
    res <- removeEndNode(r$nodes[1, ], r$points[1, ], at)
    expect_equal(nrow(res$nodes), 0)
    expect_equal(nrow(res$points), 0)
    expect_named(res$nodes, names(r$nodes))
    expect_named(res$points, names(r$points))
  }
})
