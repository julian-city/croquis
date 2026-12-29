# Load Network panel of the home page: load a network from a GTFS, from a saved
# croquis (.rds) or from the sample networks included in the package.

# Sample networks: names are the package datasets, values the button labels
SAMPLE_NETWORKS <- c(
  ligne_jaune = "STM Ligne Jaune",
  stm_metro = "STM Metro",
  mileend = "STM Mile-End bus",
  ttc_subway = "TTC Subway",
  translink = "TransLink Vancouver"
)

# Files that a GTFS must have at the root of its .zip archive
REQUIRED_GTFS_FILES <- c(
  "agency.txt",
  "routes.txt",
  "stops.txt",
  "stop_times.txt",
  "trips.txt"
)

# Prepare an SSFS for use in the app, which expects stop names in stop_seq and
# WGS 84 coordinates
prepare_ssfs_for_app <- function(ssfs) {
  stop_names <- ssfs$stops |> as.data.frame() |> select(stop_id, stop_name)

  ssfs$stop_seq <- ssfs$stop_seq |> left_join(stop_names, by = "stop_id")
  ssfs$itin <- ssfs$itin |> st_transform(4326)
  ssfs$stops <- ssfs$stops |> st_transform(4326)

  ssfs
}

# UI
loadNetworkUI <- function(id, lang = "en", collapsed = FALSE) {
  ns <- NS(id)

  # Text that follows the language selector
  i18n_span <- function(key) span(tr(key, lang), `data-i18n` = key)

  file_input <- function(input_id, accept) {
    i18n_placeholder(
      fileInput(
        ns(input_id),
        "",
        multiple = FALSE,
        accept = accept,
        buttonLabel = i18n_span("btn_browse"),
        placeholder = tr("file_placeholder", lang)
      ),
      "file_placeholder"
    )
  }

  div(
    id = "load-network-panel",
    class = paste0("collapsible-section", if (collapsed) " collapsed"),
    div(
      class = "collapsible-section-header",
      onclick = "togglePanel('load-network-panel')",
      h4(i18n_span("load_network")),
      tags$button(
        class = "floating-panel-toggle",
        if (collapsed) "+" else "\u2212"
      )
    ),
    div(
      class = "floating-panel-content",
      # Top row: GTFS + Croquis side by side
      fluidRow(
        column(
          6,
          wellPanel(
            h4(i18n_span("load_gtfs")),
            p(
              i18n_span("load_gtfs_desc"),
              tags$br(),
              tags$small(i18n_span("load_gtfs_size"))
            ),
            file_input("gtfs_file", ".zip")
          )
        ),
        column(
          6,
          wellPanel(
            h4(i18n_span("load_croquis")),
            p(i18n_span("load_croquis_desc")),
            file_input("ssfs_file", ".rds")
          )
        )
      ),
      # Bottom row: Sample networks
      wellPanel(
        h4(i18n_span("load_sample")),
        p(i18n_span("load_sample_desc")),
        lapply(names(SAMPLE_NETWORKS), function(dataset) {
          actionButton(
            ns(paste0("sample_", dataset)),
            SAMPLE_NETWORKS[[dataset]],
            class = "btn-success"
          )
        })
      )
    )
  )
}

# Dialog to choose which routes of a GTFS to import
build_route_import_dialog <- function(
  ns,
  file_name,
  routes,
  has_feed_info,
  lang
) {
  shiny::modalDialog(
    title = tr("gtfs_pick_title", lang),
    easyClose = FALSE,
    div(
      class = "route-import-dialog",
      p(tags$small(class = "text-muted", file_name)),
      div(
        class = "route-import-tools",
        tags$input(
          type = "text",
          class = "form-control",
          placeholder = tr("gtfs_pick_filter_ph", lang),
          `aria-label` = tr("gtfs_pick_filter_ph", lang),
          oninput = "filterImportRoutes(this.value)"
        ),
        # Both buttons act on the routes that the filter leaves visible
        tags$button(
          type = "button",
          class = "btn btn-default btn-sm",
          onclick = "checkImportRoutes(true)",
          tr("btn_select_all", lang)
        ),
        tags$button(
          type = "button",
          class = "btn btn-default btn-sm",
          onclick = "checkImportRoutes(false)",
          tr("btn_deselect_all", lang)
        )
      ),
      div(
        class = "route-import-list",
        shiny::checkboxGroupInput(
          ns("gtfs_routes"),
          label = NULL,
          choiceNames = lapply(seq_len(nrow(routes)), function(i) {
            build_route_label(routes[i, ])
          }),
          choiceValues = as.list(routes$route_id),
          selected = routes$route_id,
          width = "100%"
        )
      ),
      p(uiOutput(ns("gtfs_routes_count"), inline = TRUE)),
      if (has_feed_info) {
        checkboxInput(
          ns("gtfs_feed_info"),
          label = tagList(
            tr("chk_load_feed_info", lang),
            " ",
            tags$small(
              class = "text-muted",
              tr("chk_load_feed_info_note", lang)
            )
          ),
          value = FALSE,
          width = "100%"
        )
      }
    ),
    footer = tagList(
      actionButton(ns("gtfs_cancel"), tr("btn_cancel", lang)),
      actionButton(
        ns("gtfs_import"),
        tr("btn_import", lang),
        class = "btn-primary"
      )
    )
  )
}

# Server
#
# ssfs, map_center: reactiveVals of the app, set when a network is loaded
# routing_server, gtfs_workers, gtfs_max_date: reactives, passed on to
#   gtfs_to_ssfs()
# on_feed_info: function called with the first row of the feed_info table when
#   the user asks to import it
loadNetworkServer <- function(
  id,
  ssfs,
  map_center,
  routing_server,
  gtfs_workers,
  gtfs_max_date,
  on_feed_info,
  lang
) {
  moduleServer(id, function(input, output, session) {
    notify <- function(key, ..., type = "error", duration = 10) {
      showNotification(
        sprintf(tr(key, lang()), ...),
        type = type,
        duration = duration
      )
    }

    # Replace the network open in the app and centre the maps on it
    set_network <- function(network) {
      network <- prepare_ssfs_for_app(network)
      ssfs(network)

      if (nrow(network$stops) > 0) {
        bbox <- st_bbox(network$stops)
        map_center(list(
          lng = (bbox[["xmin"]] + bbox[["xmax"]]) / 2,
          lat = (bbox[["ymin"]] + bbox[["ymax"]]) / 2
        ))
      }
    }

    # --- Saved croquis ---

    observeEvent(input$ssfs_file, {
      tryCatch(
        {
          network <- readRDS(input$ssfs_file$datapath)
          validate_ssfs(network, verbose = FALSE)
          set_network(network)
          notify("notif_project_loaded", type = "message", duration = 5)
        },
        error = function(e) notify("notif_load_file_error", conditionMessage(e))
      )
    })

    # --- Sample networks ---

    lapply(names(SAMPLE_NETWORKS), function(dataset) {
      observeEvent(input[[paste0("sample_", dataset)]], {
        set_network(getExportedValue("croquis", dataset))
        notify(
          "notif_sample_loaded",
          SAMPLE_NETWORKS[[dataset]],
          type = "message",
          duration = 5
        )
      })
    })

    # --- GTFS ---

    # The GTFS waiting for the user to choose its routes: path and routes table
    gtfs_pending <- reactiveVal(NULL)

    observeEvent(input$gtfs_file, {
      file <- input$gtfs_file

      # Empty the field, so that the same file can be chosen again
      shinyjs::reset("gtfs_file")

      # The `accept` argument of the file input is only a hint to the browser's
      # file picker, so users can still select any file type
      if (tolower(tools::file_ext(file$name)) != "zip") {
        notify("notif_gtfs_not_zip", file$name)
        return()
      }

      zip_contents <- tryCatch(
        utils::unzip(file$datapath, list = TRUE)$Name,
        error = function(e) NULL,
        warning = function(w) NULL
      )
      if (is.null(zip_contents)) {
        notify("notif_gtfs_bad_zip", file$name)
        return()
      }

      missing_files <- setdiff(REQUIRED_GTFS_FILES, zip_contents)
      if (length(missing_files) > 0) {
        notify(
          "notif_gtfs_missing_files",
          file$name,
          paste(missing_files, collapse = ", ")
        )
        return()
      }

      # Only the routes table is needed to choose routes. The other tables can
      # be large, so they are read once the user has confirmed.
      routes <- tryCatch(
        gtfstools::read_gtfs(file$datapath, files = "routes") |>
          gtfs_route_info() |>
          filter(route_type %in% SSFS_ROUTE_TYPES) |>
          as.data.frame() |>
          sort_routes(),
        error = function(e) {
          notify("notif_load_file_error", conditionMessage(e))
          NULL
        }
      )
      if (is.null(routes)) {
        return()
      }
      if (nrow(routes) == 0) {
        notify("notif_gtfs_no_routes", file$name)
        return()
      }

      gtfs_pending(list(path = file$datapath, routes = routes))

      shiny::showModal(build_route_import_dialog(
        session$ns,
        file_name = file$name,
        routes = routes,
        has_feed_info = "feed_info.txt" %in% zip_contents,
        lang = lang()
      ))
    })

    # renderUI, as renderText garbles accents outside of UTF-8 locales
    output$gtfs_routes_count <- renderUI({
      pending <- req(gtfs_pending())
      sprintf(
        tr("gtfs_pick_count", lang()),
        length(input$gtfs_routes),
        nrow(pending$routes)
      )
    })

    observe({
      shinyjs::toggleState(
        "gtfs_import",
        condition = length(input$gtfs_routes) > 0
      )
    })

    observeEvent(input$gtfs_cancel, {
      gtfs_pending(NULL)
      shiny::removeModal()
    })

    observeEvent(input$gtfs_import, {
      pending <- req(gtfs_pending())
      routes <- pending$routes |> filter(route_id %in% input$gtfs_routes)
      req(nrow(routes) > 0)

      gtfs_pending(NULL)
      shiny::removeModal()

      tryCatch(
        {
          gtfs <- gtfstools::read_gtfs(pending$path)

          network <- gtfs_to_ssfs(
            gtfs,
            routes = routes$route_id,
            max_date = gtfs_max_date(),
            routing_server = routing_server(),
            workers = gtfs_workers()
          )
          set_network(network)

          if (
            isTRUE(input$gtfs_feed_info) &&
              is.data.frame(gtfs$feed_info) &&
              nrow(gtfs$feed_info) > 0
          ) {
            on_feed_info(as.list(gtfs$feed_info[1, ]))
          }

          notify("notif_gtfs_loaded", type = "message", duration = 5)

          # Routes without trips in the week being imported have no itineraries
          empty <- routes |> filter(!route_id %in% network$itin$route_id)
          if (nrow(empty) > 0) {
            empty_names <- if_else(
              is.na(empty$route_short_name) | empty$route_short_name == "",
              empty$route_long_name,
              empty$route_short_name
            )
            notify(
              "notif_gtfs_routes_empty",
              paste(
                c(utils::head(empty_names, 10), if (nrow(empty) > 10) "..."),
                collapse = ", "
              ),
              type = "warning"
            )
          }
        },
        croquis_no_service = function(e) notify("notif_gtfs_no_service"),
        error = function(e) notify("notif_load_file_error", conditionMessage(e))
      )
    })
  })
}
