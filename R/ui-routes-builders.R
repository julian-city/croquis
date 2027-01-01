# Build the agency <option> HTML for a <select>
build_agency_options <- function(agencies, selected_id = NULL) {
  if (nrow(agencies) == 0) {
    return("")
  }
  paste0(
    sapply(seq_len(nrow(agencies)), function(i) {
      sel <- if (
        !is.null(selected_id) &&
          agencies$agency_id[i] == selected_id
      ) {
        " selected"
      } else {
        ""
      }
      paste0(
        '<option value="',
        agencies$agency_id[i],
        '"',
        sel,
        '>',
        agencies$agency_id[i],
        '</option>'
      )
    }),
    collapse = ""
  )
}

# Build the route type <option> HTML for a <select>
build_route_type_options <- function(selected_type = 3L, lang = "en") {
  route_types <- c(
    "3" = tr("route_type_bus", lang),
    "0" = tr("route_type_tram", lang),
    "1" = tr("route_type_metro", lang),
    "2" = tr("route_type_rail", lang),
    "4" = tr("route_type_ferry", lang),
    "5" = tr("route_type_cable_tram", lang),
    "6" = tr("route_type_gondola", lang),
    "7" = tr("route_type_funicular", lang),
    "11" = tr("route_type_trolleybus", lang),
    "12" = tr("route_type_monorail", lang)
  )
  paste0(
    sapply(names(route_types), function(val) {
      sel <- if (as.character(selected_type) == val) " selected" else ""
      paste0(
        '<option value="',
        val,
        '"',
        sel,
        '>',
        route_types[val],
        '</option>'
      )
    }),
    collapse = ""
  )
}

# Build the route inline form (used for both add and edit)
build_route_form <- function(agencies, route = NULL, lang = "en") {
  agency_opts <- build_agency_options(
    agencies,
    selected_id = if (!is.null(route)) route$agency_id else NULL
  )
  rt_opts <- build_route_type_options(
    selected_type = if (!is.null(route)) route$route_type else 3L,
    lang = lang
  )

  div(
    class = "route-edit-form",
    tags$label(
      tr("lbl_route_id", lang),
      info_popover(
        tr("pop_route_id", lang),
        "https://gtfs.org/schedule/reference/#routestxt",
        lang = lang
      )
    ),
    tags$input(
      type = "text",
      id = "inline_route_id",
      value = if (!is.null(route)) route$route_id else NULL,
      placeholder = if (is.null(route)) tr("route_ph_id", lang) else NULL
    ),
    tags$label(
      tr("lbl_agency", lang),
      info_popover(
        tr("pop_route_agency", lang),
        "https://gtfs.org/schedule/reference/#routestxt",
        lang = lang
      )
    ),
    htmltools::HTML(paste0(
      '<select id="inline_agency_id">',
      agency_opts,
      '</select>'
    )),
    tags$label(
      tr("lbl_short_name", lang),
      info_popover(
        tr("pop_route_short_name", lang),
        "https://gtfs.org/schedule/reference/#routestxt",
        lang = lang
      )
    ),
    tags$input(
      type = "text",
      id = "inline_route_short_name",
      value = if (!is.null(route)) route$route_short_name else NULL,
      placeholder = if (is.null(route)) {
        tr("route_ph_short_name", lang)
      } else {
        NULL
      }
    ),
    tags$label(
      tr("lbl_long_name", lang),
      info_popover(
        tr("pop_route_long_name", lang),
        "https://gtfs.org/schedule/reference/#routestxt",
        lang = lang
      )
    ),
    tags$input(
      type = "text",
      id = "inline_route_long_name",
      value = if (!is.null(route)) route$route_long_name else NULL,
      placeholder = if (is.null(route)) tr("route_ph_long_name", lang) else NULL
    ),
    tags$label(
      tr("lbl_route_type", lang),
      info_popover(
        tr("pop_route_type", lang),
        "https://gtfs.org/schedule/reference/#routestxt",
        lang = lang
      )
    ),
    htmltools::HTML(paste0(
      '<select id="inline_route_type">',
      rt_opts,
      '</select>'
    )),
    tags$label(
      tr("lbl_route_colour", lang),
      info_popover(
        tr("pop_route_colour", lang),
        "https://gtfs.org/schedule/reference/#routestxt",
        lang = lang
      )
    ),
    tags$input(
      type = "color",
      id = "inline_route_color",
      value = if (!is.null(route)) {
        paste0("#", route$route_color)
      } else {
        "#92C5DE"
      },
      style = "height: 30px; padding: 2px;"
    ),
    tags$label(
      tr("lbl_text_colour", lang),
      info_popover(
        tr("pop_route_text_colour", lang),
        "https://gtfs.org/schedule/reference/#routestxt",
        lang = lang
      )
    ),
    tags$input(
      type = "color",
      id = "inline_route_text_color",
      value = if (!is.null(route)) {
        paste0("#", route$route_text_color)
      } else {
        "#000000"
      },
      style = "height: 30px; padding: 2px;"
    ),
    div(
      class = "btn-row",
      tags$button(
        class = "btn-save",
        onclick = "saveRouteFromForm()",
        htmltools::HTML(paste0("&#10003; ", tr("btn_save", lang)))
      ),
      tags$button(
        class = "btn-cancel",
        onclick = "cancelRouteEdit()",
        tr("btn_cancel", lang)
      )
    )
  )
}

# Colour badge and names of a route, as shown in every list of routes
build_route_label <- function(route) {
  has_color <- !is.na(route$route_color) && nzchar(route$route_color)
  color <- if (has_color) paste0("#", route$route_color) else "#05AEEF"

  tagList(
    div(
      class = "route-color-badge",
      style = paste0("background-color: ", color, ";")
    ),
    div(
      class = "route-info",
      div(
        class = "route-info-display",
        span(class = "route-short-name", route$route_short_name),
        span(class = "route-long-name", route$route_long_name)
      )
    )
  )
}

# Order in which routes are listed: by type, then by short name
sort_routes <- function(routes) {
  routes[order(routes$route_type, routes$route_short_name), ]
}

# Eye icon at the end of a route or itinerary row. Both icons are in the button,
# and the class of the row picks the one to display: "map-hidden", "map-partial"
# (routes with some itineraries hidden) or none.
build_visibility_btn <- function(onclick, lang = "en") {
  tags$button(
    class = "route-action-btn visibility-btn",
    onclick = paste0("event.stopPropagation(); ", onclick),
    title = tr("routes_toggle_visibility", lang),
    htmltools::HTML(
      '<i class="fa-solid fa-eye"></i><i class="fa-solid fa-eye-slash"></i>'
    )
  )
}

# Build a normal (non-editing) route row
#
# map_state: "shown", "partial" or "hidden" (see routeMapState()), or NA for a
# route without itineraries, which has nothing to show or hide.
build_route_row <- function(
  route,
  is_expanded,
  map_state = "shown",
  lang = "en"
) {
  expand_icon <- if (is_expanded) {
    htmltools::HTML("&#9660;")
  } else {
    htmltools::HTML("&#9654;")
  }

  div(
    class = paste0(
      "route-list-row",
      if (is_expanded) " expanded" else "",
      if (map_state %in% c("hidden", "partial")) paste0(" map-", map_state)
    ),
    `data-route-id` = route$route_id,
    onclick = sprintf("toggleRouteExpand('%s')", route$route_id),
    tags$button(
      class = "route-action-btn expand-btn",
      onclick = sprintf(
        "event.stopPropagation(); toggleRouteExpand('%s')",
        route$route_id
      ),
      expand_icon
    ),
    build_route_label(route),
    if (!is.na(map_state)) {
      build_visibility_btn(
        sprintf("toggleRouteVisibility('%s')", route$route_id),
        lang
      )
    }
  )
}

# Build the itinerary inline form (used for both add and edit)
build_itin_form <- function(
  itin_id,
  direction_id,
  trip_headsign = "",
  is_new = TRUE,
  lang = "en"
) {
  dir_sel_0 <- if (as.integer(direction_id) == 0) " selected" else ""
  dir_sel_1 <- if (as.integer(direction_id) == 1) " selected" else ""

  save_label <- if (is_new) {
    tr("btn_create", lang)
  } else {
    htmltools::HTML(paste0("&#10003; ", tr("btn_save", lang)))
  }

  div(
    class = "itin-edit-form",
    tags$label(
      tr("lbl_itin_id", lang),
      info_popover(
        tr("pop_itin_id", lang),
        lang = lang
      )
    ),
    tags$input(type = "text", id = "inline_itin_id", value = itin_id),
    tags$label(
      tr("lbl_direction", lang),
      info_popover(
        tr("pop_direction", lang),
        "https://gtfs.org/documentation/schedule/reference/#tripstxt",
        lang = lang
      )
    ),
    htmltools::HTML(paste0(
      '<select id="inline_direction_id" onchange="onDirectionChanged()">',
      '<option value="0"',
      dir_sel_0,
      '>',
      tr("lbl_outbound", lang),
      '</option>',
      '<option value="1"',
      dir_sel_1,
      '>',
      tr("lbl_inbound", lang),
      '</option>',
      '</select>'
    )),
    tags$label(
      tr("lbl_trip_headsign", lang),
      info_popover(
        tr("pop_trip_headsign", lang),
        "https://gtfs.org/documentation/schedule/reference/#tripstxt",
        lang = lang
      )
    ),
    tags$input(
      type = "text",
      id = "inline_trip_headsign",
      value = if (!is_new) trip_headsign else NULL,
      placeholder = if (is_new) tr("itin_ph_headsign", lang) else NULL
    ),
    div(
      class = "btn-row",
      tags$button(
        class = "btn-save",
        onclick = "saveItinFromForm()",
        save_label
      ),
      tags$button(
        class = "btn-cancel",
        onclick = "cancelItinEdit()",
        tr("btn_cancel", lang)
      )
    )
  )
}

# Build a normal (non-editing) itinerary row
#
# Optional detail parameters (first_stop_name, last_stop_name,
# stop_count, distance_km) add endpoint and metrics sub-rows
# beneath the headsign. When NULL / 0 the sub-rows are omitted,
# so newly created itineraries with no stops degrade gracefully.
#
# is_hidden: whether the itinerary is hidden from the map. The active itinerary
# is being edited, so it is always on the map and has no eye icon.
build_itin_row <- function(
  itin,
  is_active,
  is_hidden = FALSE,
  first_stop_name = NULL,
  last_stop_name = NULL,
  stop_count = 0L,
  distance_km = NULL,
  lang = "en"
) {
  # -- detail sub-rows (conditionally built) ------------------------------

  # Origin stop (row 2)
  endpoint_from <- if (!is.null(first_stop_name)) {
    div(class = "itin-detail-endpoints", first_stop_name)
  } else {
    NULL
  }

  # Destination stop (row 3, prefixed with ->)
  endpoint_to <- if (!is.null(last_stop_name)) {
    div(class = "itin-detail-endpoints", paste0("-> ", last_stop_name))
  } else {
    NULL
  }

  # Metrics (row 4)
  metrics_row <- if (stop_count > 0 && !is.null(distance_km)) {
    div(
      class = "itin-detail-metrics",
      sprintf(tr("itin_detail_metrics", lang), stop_count, distance_km)
    )
  } else {
    NULL
  }

  # -- row assembly -------------------------------------------------------
  div(
    class = paste0(
      "itin-list-row",
      if (is_active) " active-itin" else if (is_hidden) " map-hidden"
    ),
    `data-itin-id` = if (!is_active) itin$itin_id,
    onclick = sprintf("viewItinFromList('%s')", itin$itin_id),
    span(
      class = "itin-direction-badge",
      if (as.integer(itin$direction_id) == 0) {
        tr("lbl_dir_out", lang)
      } else {
        tr("lbl_dir_in", lang)
      }
    ),
    div(
      class = "itin-info",
      div(
        class = "itin-info-display",
        span(class = "itin-headsign", itin$trip_headsign),
        span(class = "itin-id-display", paste0("(", itin$itin_id, ")"))
      ),
      endpoint_from,
      endpoint_to,
      metrics_row
    ),
    div(
      class = "route-actions",
      tags$button(
        class = "route-action-btn edit-btn",
        onclick = sprintf(
          "event.stopPropagation(); editItinFromList('%s')",
          itin$itin_id
        ),
        title = tr("itin_edit_title", lang),
        htmltools::HTML("&#9998;")
      ),
      tags$button(
        class = "route-action-btn",
        onclick = sprintf(
          "event.stopPropagation(); copyItinFromList('%s')",
          itin$itin_id
        ),
        title = tr("itin_copy_title", lang),
        htmltools::HTML('<i class="fa-solid fa-clone"></i>')
      ),
      tags$button(
        class = "route-action-btn delete-btn",
        onclick = sprintf(
          "event.stopPropagation(); deleteItinFromList('%s')",
          itin$itin_id
        ),
        title = tr("itin_delete_title", lang),
        htmltools::HTML('<i class="fa-solid fa-trash"></i>')
      ),
      if (!is_active) {
        build_visibility_btn(
          sprintf("toggleItinVisibility('%s')", itin$itin_id),
          lang
        )
      }
    )
  )
}
