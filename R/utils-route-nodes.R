#' Reroute segments around a moved node
#'
#' Recalculates the route point geometry when a node (stop or waypoint) is
#' moved to new coordinates. Handles all positional cases: single node, first
#' node, last node, and middle node.
#'
#' All existing node attributes (node_id, is_stop, stop_id, etc.) are
#' preserved on the moved node. Callers that need to change attributes (e.g.,
#' converting a waypoint to a stop) should modify the returned `nodes` data
#' frame at row `node_idx` after the call.
#'
#' @param nodes Data frame of route nodes with at minimum: `node_id`, `lng`,
#'   `lat`, `is_stop`, `stop_id`, `stop_name`, `speed_factor`, `index`.
#' @param points Data frame of route points with columns: `index`, `lng`,
#'   `lat`.
#' @param node_idx Integer. Row index (not `node_id`) of the node being moved.
#' @param new_lng Numeric. New longitude for the node.
#' @param new_lat Numeric. New latitude for the node.
#' @param drawing_mode Character. Either `"network"` or `"free"`.
#' @param routing_server Character. The routing server to use (e.g. `"Valhalla"`, `"OSRM"`).
#' @param preserve_shape Logical. Only used when `drawing_mode` is `"free"`.
#'   If `TRUE`, the existing shape points between the neighbouring nodes are
#'   kept and bent smoothly towards the new position (see
#'   `elasticMoveNode()`); the neighbouring nodes stay fixed. If `FALSE`
#'   (default), the segments to the neighbouring nodes are redrawn as straight
#'   lines.
#' @return A list with elements `nodes` and `points`, each a data frame with
#'   updated coordinates and indices. Row names are reset to
#'   `1:nrow(...)`.
#' @keywords internal
rerouteNodeSegments <- function(
  nodes,
  points,
  node_idx,
  new_lng,
  new_lat,
  drawing_mode,
  routing_server,
  preserve_shape = FALSE
) {
  # --- Single node ---
  if (nrow(nodes) == 1) {
    nodes$lng <- new_lng
    nodes$lat <- new_lat
    points$lng <- new_lng
    points$lat <- new_lat

    return(list(nodes = nodes, points = points))
  }

  # --- Free drawing, keep the existing shape ---
  if (identical(drawing_mode, "free") && isTRUE(preserve_shape)) {
    return(elasticMoveNode(nodes, points, node_idx, new_lng, new_lat))
  }

  # --- First node ---
  if (node_idx == 1) {
    nb_points_before <- nodes[2, ]$index - 1

    new_segment <- generateRouteSegment(
      c(new_lng, new_lat),
      c(nodes[2, ]$lng, nodes[2, ]$lat),
      drawing_mode = drawing_mode,
      routing_server = routing_server
    )

    new_points <-
      new_segment[1:(nrow(new_segment) - 1), ] |>
      mutate(index = row_number(), .before = "lng")

    adj_index <- nrow(new_points) - nb_points_before

    points <-
      rbind(
        new_points,
        points[(nb_points_before + 1):nrow(points), ] |>
          mutate(index = index + adj_index)
      )

    nodes[1, ]$lng <- new_lng
    nodes[1, ]$lat <- new_lat

    nodes <-
      rbind(
        nodes[1, ],
        nodes[2:nrow(nodes), ] |>
          mutate(index = index + adj_index)
      )

    # --- Last node ---
  } else if (node_idx == nrow(nodes)) {
    prev_idx <- node_idx - 1

    new_segment <- generateRouteSegment(
      c(nodes[prev_idx, ]$lng, nodes[prev_idx, ]$lat),
      c(new_lng, new_lat),
      drawing_mode = drawing_mode,
      routing_server = routing_server
    )

    nb_points_retained <- nodes[prev_idx, ]$index

    new_points <-
      new_segment[2:nrow(new_segment), ] |>
      mutate(index = row_number() + nb_points_retained, .before = "lng")

    points <-
      rbind(
        points[1:nb_points_retained, ],
        new_points
      )

    nodes[node_idx, ]$lng <- new_lng
    nodes[node_idx, ]$lat <- new_lat
    nodes[node_idx, ]$index <- max(points$index)

    # --- Middle node ---
  } else {
    before_idx <- node_idx - 1
    after_idx <- node_idx + 1

    nodes_a <- nodes[1:before_idx, ]
    nodes_a_idx_max <- max(nodes_a$index)
    points_a <- points[1:nodes_a_idx_max, ]

    nodes_d <- nodes[after_idx:nrow(nodes), ]
    nodes_d_idx_min <- min(nodes_d$index)
    points_d <- points[nodes_d_idx_min:nrow(points), ]

    nb_points_bc_before <-
      min(points_d$index) - max(points_a$index) - 1

    segment_b <- generateRouteSegment(
      c(nodes[before_idx, ]$lng, nodes[before_idx, ]$lat),
      c(new_lng, new_lat),
      drawing_mode = drawing_mode,
      routing_server = routing_server
    )

    points_b <-
      segment_b[2:nrow(segment_b), ] |>
      mutate(index = row_number() + nodes_a_idx_max, .before = "lng")

    points_b_idx_max <- max(points_b$index)

    segment_c <- generateRouteSegment(
      c(new_lng, new_lat),
      c(nodes[after_idx, ]$lng, nodes[after_idx, ]$lat),
      drawing_mode = drawing_mode,
      routing_server = routing_server
    )

    # Drop the first (moved node) and last (next node) rows. Negative
    # indexing yields zero rows for a 2-row segment, whereas
    # 2:(nrow - 1) would evaluate to 2:1 and duplicate the segment backwards.
    points_c <-
      segment_c[-c(1, nrow(segment_c)), , drop = FALSE] |>
      mutate(index = row_number() + points_b_idx_max, .before = "lng")

    points_bc <- rbind(points_b, points_c)

    nb_points_bc_after <- nrow(points_bc)
    adj_index_d <- nb_points_bc_after - nb_points_bc_before

    points_d <-
      points_d |>
      mutate(index = index + adj_index_d)

    nodes_d <-
      nodes_d |>
      mutate(index = index + adj_index_d)

    # Preserve all existing attributes; update only coordinates and index
    node_moved <- nodes[node_idx, , drop = FALSE]
    node_moved$lng <- new_lng
    node_moved$lat <- new_lat
    node_moved$index <- points_b_idx_max

    points <- rbind(points_a, points_b, points_c, points_d)
    nodes <- rbind(nodes_a, node_moved, nodes_d)
  }

  row.names(points) <- 1:nrow(points)
  row.names(nodes) <- 1:nrow(nodes)

  list(nodes = nodes, points = points)
}

#' Move a node while keeping the shape around it (elastic move)
#'
#' Moves the node at row `node_idx` to new coordinates and bends the existing
#' shape towards it instead of redrawing it. Every shape point between the
#' previous node and the next node is shifted by a fraction of the move: 1 at
#' the moved node, tapering linearly (by distance along the line) to 0 at the
#' neighbouring nodes, which stay fixed. When the first (or last) node is
#' moved, the shape points before (or after) it move with it in full.
#'
#' The number of points is unchanged, so node and point indices are not
#' modified; only coordinates change.
#'
#' @param nodes Data frame of route nodes (see `rerouteNodeSegments()`).
#' @param points Data frame of route points with columns `index`, `lng`,
#'   `lat`.
#' @param node_idx Integer. Row index (not `node_id`) of the node being moved.
#' @param new_lng,new_lat Numeric. New coordinates for the node.
#' @return A list with elements `nodes` and `points`.
#' @noRd
elasticMoveNode <- function(nodes, points, node_idx, new_lng, new_lat) {
  n_pts <- nrow(points)
  k <- nodes$index[node_idx]

  d_lng <- new_lng - points$lng[k]
  d_lat <- new_lat - points$lat[k]

  # Length of the edge ending at each point (equirectangular approximation,
  # accurate enough at city scale). edge_len[j] is the edge from j - 1 to j.
  lng_scale <- cos(points$lat[k] * pi / 180)
  edge_len <- c(
    0,
    sqrt((diff(points$lng) * lng_scale)^2 + diff(points$lat)^2)
  )

  # Fraction (0 to 1) of the distance travelled along the ascending point
  # indices `ix` (at least 2). Falls back to an index-based ramp when the
  # span has zero length (duplicate points).
  ramp_up <- function(ix) {
    d <- cumsum(c(0, edge_len[ix[-1]]))
    total <- d[length(d)]
    if (total > 0) d / total else seq(0, 1, length.out = length(ix))
  }

  w <- numeric(n_pts)

  # Left side: from the previous node (weight 0) up to the moved node (1).
  # The first node drags any shape tail before it in full.
  if (node_idx == 1) {
    w[1:k] <- 1
  } else {
    lo <- nodes$index[node_idx - 1]
    if (lo < k) w[lo:k] <- ramp_up(lo:k)
  }

  # Right side: from the moved node (1) down to the next node (0).
  # The last node drags any shape tail after it in full.
  if (node_idx == nrow(nodes)) {
    w[k:n_pts] <- 1
  } else {
    hi <- nodes$index[node_idx + 1]
    if (hi > k) w[k:hi] <- 1 - ramp_up(k:hi)
  }

  w[k] <- 1

  points$lng <- points$lng + w * d_lng
  points$lat <- points$lat + w * d_lat
  # Exact coordinates for the moved node (avoids floating-point drift)
  points$lng[k] <- new_lng
  points$lat[k] <- new_lat

  nodes$lng[node_idx] <- new_lng
  nodes$lat[node_idx] <- new_lat

  row.names(points) <- seq_len(n_pts)
  row.names(nodes) <- seq_len(nrow(nodes))

  list(nodes = nodes, points = points)
}

#' Extend a route from its start or its end
#'
#' Adds one node (waypoint or stop) at either end of the route and draws the
#' segment that connects it to the tip of the line, following `drawing_mode`.
#' At the start, the segment is generated from the new node to the existing
#' line, so that one-way streets are respected in the direction of travel.
#'
#' The line can continue past its first or last node (common in imported GTFS
#' shapes, and when an itinerary is saved with a waypoint at its end). That part
#' of the line is kept, and its tip becomes a waypoint. Otherwise, removing or
#' moving the new node would also redraw the line up to the nearest stop.
#'
#' @param nodes Data frame of route nodes (see `rerouteNodeSegments()`), with
#'   at least one row.
#' @param points Data frame of route points with columns `index`, `lng`,
#'   `lat`.
#' @param lng,lat Numeric. Coordinates of the new node.
#' @param at Character. End of the route to extend: `"end"` or `"start"`.
#' @param drawing_mode,routing_server See `rerouteNodeSegments()`.
#' @param stop One-row data frame with `stop_id` and `stop_name` if the new
#'   node is a stop, or `NULL` (default) for a waypoint.
#' @return A list with elements `nodes` and `points`. Point indices and node
#'   ids are renumbered from 1.
#' @noRd
extendRoute <- function(
  nodes,
  points,
  lng,
  lat,
  at = c("end", "start"),
  drawing_mode,
  routing_server,
  stop = NULL
) {
  at <- match.arg(at)
  at_start <- at == "start"

  new_node <- function(lng, lat, index, stop = NULL) {
    is_stop <- !is.null(stop)
    data.frame(
      node_id = 0L, # renumbered below
      lng = lng,
      lat = lat,
      is_stop = is_stop,
      stop_id = if (is_stop) stop$stop_id else "",
      stop_name = if (is_stop) stop$stop_name else "",
      speed_factor = if (is_stop) 1 else NA_real_,
      index = index,
      stringsAsFactors = FALSE
    )
  }
  add_node <- function(node) {
    if (at_start) rbind(node, nodes) else rbind(nodes, node)
  }

  tip_idx <- if (at_start) 1L else nrow(points)
  tip <- c(points$lng[tip_idx], points$lat[tip_idx])

  # Keep any line past the first or last node: its tip becomes a waypoint
  end_node_idx <- nodes$index[if (at_start) 1 else nrow(nodes)]
  if (end_node_idx != tip_idx) {
    nodes <- add_node(new_node(tip[1], tip[2], tip_idx))
  }

  new_point <- c(lng, lat)
  segment <- generateRouteSegment(
    if (at_start) new_point else tip,
    if (at_start) tip else new_point,
    drawing_mode = drawing_mode,
    routing_server = routing_server
  )

  # Drop the point of the segment that coincides with the tip of the line
  shared <- if (at_start) nrow(segment) else 1
  added <- data.frame(index = 0L, segment[-shared, c("lng", "lat")])

  points <- if (at_start) rbind(added, points) else rbind(points, added)
  points$index <- seq_len(nrow(points))

  if (at_start) {
    nodes$index <- nodes$index + nrow(added)
  }
  nodes <- add_node(new_node(
    lng,
    lat,
    if (at_start) 1L else nrow(points),
    stop
  ))
  nodes$node_id <- seq_len(nrow(nodes))

  row.names(points) <- seq_len(nrow(points))
  row.names(nodes) <- seq_len(nrow(nodes))

  list(nodes = nodes, points = points)
}

#' Remove the first or last node of a route
#'
#' The line is trimmed back to the next remaining node.
#'
#' @param nodes,points See `extendRoute()`.
#' @param at Character. Node to remove: the last (`"end"`) or the first
#'   (`"start"`).
#' @return A list with elements `nodes` and `points`, both with zero rows if
#'   the only node was removed.
#' @noRd
removeEndNode <- function(nodes, points, at = c("end", "start")) {
  at <- match.arg(at)

  nodes <- nodes[-(if (at == "start") 1 else nrow(nodes)), ]
  if (nrow(nodes) == 0) {
    return(list(nodes = nodes, points = points[0, ]))
  }

  if (at == "start") {
    nb_removed <- nodes$index[1] - 1
    points <- points[points$index > nb_removed, ]
    nodes$index <- nodes$index - nb_removed
  } else {
    points <- points[points$index <= max(nodes$index), ]
  }

  points$index <- seq_len(nrow(points))
  nodes$node_id <- seq_len(nrow(nodes))
  row.names(points) <- seq_len(nrow(points))
  row.names(nodes) <- seq_len(nrow(nodes))

  list(nodes = nodes, points = points)
}
