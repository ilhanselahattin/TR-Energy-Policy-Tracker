# =============================================================================
# build_golden.R — what the Shiny app shows, recorded for the web version to match
# -----------------------------------------------------------------------------
# The web version (web/) re-implements app/server.R in JavaScript. This script
# is the yardstick: it starts the REAL server under shiny::testServer(), sets
# the inputs of a scenario, and records what the reader would see —
#
#   - the text of every panel (renderUI / renderText outputs, as HTML);
#   - every marker sent to each map, with position, size, colour, outline,
#     label and popup, captured from the leaflet calls themselves;
#   - the reactive data behind the two charts (the plots are images, so
#     their inputs are compared instead);
#   - the CSV download, byte for byte apart from the timestamp.
#
# tests/web/test_web.mjs then drives web/atlas-core.js through the same
# scenarios and compares. Nothing here re-implements the app's logic: if the
# app changes, rerun this and the comparison follows the app.
#
#   Rscript tests/web/build_golden.R        # writes tests/web/golden.json
# =============================================================================

options(encoding = "UTF-8")
suppressPackageStartupMessages({
  library(shiny)
  library(jsonlite)
})

root <- normalizePath(".", winslash = "/")
while (!file.exists(file.path(root, "KARBON_ATLASI.md"))) {
  up <- dirname(root)
  if (identical(up, root)) stop("Run from inside the project.", call. = FALSE)
  root <- up
}
APP_DIR <- file.path(root, "app")
OUT     <- file.path(root, "tests", "web", "golden.json")

facilities <- readRDS(file.path(root, "data", "processed", "facilities.rds"))
ALL_SECTORS_DATA <- unique(facilities$sector)


# --- capturing what reaches the map ------------------------------------------
# leafletProxy() calls are messages to a browser that testServer does not have,
# so the calls themselves are traced: every addCircleMarkers / addMarkers call
# records its resolved arguments here.
LOG <- new.env()
LOG$calls <- list()

resolve <- function(x, data) {
  if (inherits(x, "formula")) leaflet:::resolveFormula(x, data) else x
}

trace_body <- quote({
  # The native pipe nests the calls (addMarkers(addCircleMarkers(proxy, ...))),
  # so the inner call is forced here first and is recorded in drawing order.
  force(map)
  .d <- if (exists("data", inherits = FALSE)) data else NULL
  .rec <- list(fn = .fn,
               group   = if (!is.null(group)) as.character(resolve(group, .d)) else NULL,
               layerId = if (!is.null(layerId)) as.character(layerId) else NULL,
               lng = resolve(lng, .d), lat = resolve(lat, .d))
  if (.fn == "addCircleMarkers") {
    .rec$radius      <- resolve(radius, .d)
    .rec$fillColor   <- resolve(fillColor, .d)
    .rec$fillOpacity <- resolve(fillOpacity, .d)
    .rec$color       <- resolve(color, .d)
    .rec$weight      <- resolve(weight, .d)
    .rec$opacity     <- resolve(opacity, .d)
    .rec$fill        <- resolve(fill, .d)
    .rec$dashArray   <- resolve(dashArray, .d)
  } else {
    .rec$iconUrl     <- icon$iconUrl
    .rec$iconWidth   <- icon$iconWidth
    .rec$iconAnchorX <- icon$iconAnchorX
    .rec$iconAnchorY <- icon$iconAnchorY
    .rec$className   <- icon$className
  }
  .rec$label <- if (!is.null(label)) as.character(resolve(label, .d)) else NULL
  .rec$popup <- if (!is.null(popup)) as.character(resolve(popup, .d)) else NULL
  LOG$calls[[length(LOG$calls) + 1]] <- .rec
})

# The recorder is spliced into the head of each function's body and the new
# function is put in BOTH places the app can find it: the leaflet namespace and
# the attached package. base::trace() was tried first and recorded the symbol
# layer but never the dot layer drawn in the same pipe, so it is not used.
suppressPackageStartupMessages(library(leaflet))
instrument <- function(name) {
  f <- get(name, envir = asNamespace("leaflet"))
  rec <- do.call(substitute, list(trace_body, list(.fn = name)))
  body(f) <- call("{", rec, body(f))
  for (env in list(asNamespace("leaflet"), as.environment("package:leaflet"))) {
    unlockBinding(name, env)
    assign(name, f, envir = env)
    lockBinding(name, env)
  }
}
instrument("addCircleMarkers")
instrument("addMarkers")

# The last call per group is what the map shows (each observer clears its group
# before adding).
markers_by_group <- function() {
  out <- list()
  for (cl in LOG$calls) {
    if (is.null(cl$group)) next
    for (grp in unique(cl$group)) {
      # A call may carry one group per marker (the fleet map's year groups);
      # those are kept whole under a single key.
      key <- if (length(unique(cl$group)) > 1) "fleet_years" else grp
      out[[key]] <- cl
    }
  }
  out
}


# --- reading outputs -----------------------------------------------------------
html_of <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.list(x) && !is.null(x$html)) return(as.character(x$html))
  as.character(x)
}
safe_out <- function(expr) tryCatch(html_of(expr), error = function(e) NULL)


# --- scenarios ------------------------------------------------------------------
# Each is a list of map-tab inputs over the interface defaults, plus optional
# selections. Chosen to pass through every branch of the filter and of the
# panels: every year (observed, projected, partial), each population, each
# ownership and route choice, provinces, the captive and fleet switches, and
# facilities whose detail panel takes each optional block.
DEFAULTS <- list(
  tab = "map", year = 2024L,
  asset_classes = c("industrial", "energy"), sectors = ALL_SECTORS_DATA,
  provinces = NULL, only_captive = FALSE, ownership_filter = "all",
  route_filter = "all", show_fleet = FALSE, flag_uncertain = FALSE,
  fleet_year = 2026L, fleet_chart_mode = "cum", show_policy = TRUE)

pick <- function(cond) facilities$facility_id[which(cond)[1]]
own  <- readRDS(file.path(root, "data", "processed", "ownership.rds"))
SELECT <- unique(na.omit(c(
  pick(facilities$sector == "iron-and-steel" & facilities$process_route %in% "EAF"),
  pick(facilities$sector == "iron-and-steel" & facilities$process_route %in% "BF-BOF + EAF"),
  pick(facilities$sector == "cement" & !is.na(facilities$cap_clinker_mtpa)),
  pick(facilities$sector == "aluminum"),
  pick(facilities$is_captive %in% TRUE),
  pick(facilities$sector == "coal-mining"),
  pick(facilities$sector == "oil-and-gas-transport"),
  pick(facilities$facility_id %in% own$facility_id[own$is_eu]),
  pick(!facilities$facility_id %in% own$facility_id),
  pick(facilities$geocode_quality == "offshore"),
  pick(facilities$geocode_quality == "boundary_proximate"),
  pick(is.na(facilities$commissioning_year))
)))

scenarios <- c(
  lapply(2021:2026, function(y) list(name = paste0("year-", y), year = y)),
  list(
    list(name = "industrial", asset_classes = "industrial"),
    list(name = "energy-2025", asset_classes = "energy", year = 2025L),
    list(name = "no-class", asset_classes = character(0)),
    list(name = "cement", sectors = "cement"),
    list(name = "steel-alu-2026", sectors = c("iron-and-steel", "aluminum"), year = 2026L),
    list(name = "hatay", provinces = "Hatay"),
    list(name = "zonguldak-kocaeli", provinces = c("Zonguldak", "Kocaeli")),
    list(name = "captive", only_captive = TRUE),
    list(name = "fleet-on", show_fleet = TRUE),
    list(name = "fleet-on-izmir", show_fleet = TRUE, provinces = "İzmir"),
    list(name = "uncertain-2025", flag_uncertain = TRUE, year = 2025L),
    list(name = "industrial-eaf-2026", asset_classes = "industrial",
         route_filter = "EAF", year = 2026L)
  ),
  lapply(c("eu", "eu_certain", "foreign", "foreign_certain", "unknown"),
         function(o) list(name = paste0("own-", o), ownership_filter = o)),
  lapply(SELECT, function(id) list(name = paste0("select-", id), select = id)),
  list(list(name = "select-projected", select = SELECT[1], year = 2025L),
       list(name = "select-2026", select = SELECT[3], year = 2026L))
)

# Route choices come from the app itself (they are built from the data).
route_values <- local({
  e <- new.env()
  old <- setwd(APP_DIR); on.exit(setwd(old))
  sys.source("global.R", envir = e, keep.source = FALSE)
  unname(e$ROUTE_CHOICES)
})
scenarios <- c(scenarios, lapply(setdiff(route_values, "all"), function(r)
  list(name = paste0("route-", r), route_filter = r)))

FLEET_SCENARIOS <- list(
  list(name = "fleet-2026", fleet_year = 2026L),
  list(name = "fleet-2000", fleet_year = 2000L),
  list(name = "fleet-2012-add", fleet_year = 2012L, fleet_chart_mode = "add"),
  list(name = "fleet-2023-nopolicy", fleet_year = 2023L, show_policy = FALSE)
)

MAP_OUTPUTS <- c("year_status", "year_warning", "status_strip", "map_tag_year",
                 "map_tag_n", "map_title", "trend_note", "facility_detail",
                 "ownership_panel", "geocode_summary", "commissioning_summary",
                 "fleet_summary")
FLEET_OUTPUTS <- c("fleet_year_status", "fleet_map_title", "fleet_strip",
                   "fleet_plot_note", "policy_panel", "fleet_coverage_panel")

results <- list(map = list(), fleet = list(), static = list(), csv = list())

shiny::testServer(APP_DIR, {
  apply_inputs <- function(sc) {
    inp <- modifyList(DEFAULTS, sc[setdiff(names(sc), c("name", "select"))],
                      keep.null = TRUE)
    do.call(session$setInputs, inp)
    session$elapse(400)                    # past both 250 ms debounces
  }

  for (sc in scenarios) {
    apply_inputs(list())                   # reset first: no state carries over
    session$setInputs(map_marker_click = NULL)
    selected_id(NULL)
    LOG$calls <- list()
    apply_inputs(sc)
    if (!is.null(sc$select)) {
      session$setInputs(map_marker_click = list(id = paste0("d|", sc$select)))
      session$elapse(50)
    }
    session$flushReact()

    outs <- lapply(MAP_OUTPUTS, function(o) safe_out(output[[o]]))
    names(outs) <- MAP_OUTPUTS
    ts <- tryCatch(as.data.frame(trend_series()), error = function(e) NULL)

    results$map[[sc$name]] <<- list(
      inputs   = sc,
      ids      = selected_facilities()$facility_id,
      outputs  = outs,
      trend    = ts,
      markers  = markers_by_group()
    )
  }

  # CSV: three scenarios are enough to fix the format; the content follows the
  # filtered set, which every map scenario above already checks.
  for (nm in c("year-2024", "year-2026", "industrial-eaf-2026")) {
    sc <- results$map[[nm]]$inputs
    apply_inputs(list()); apply_inputs(sc); session$flushReact()
    path <- output$download_csv
    raw  <- readBin(path, "raw", file.size(path))
    txt  <- rawToChar(raw); Encoding(txt) <- "UTF-8"
    results$csv[[nm]] <<- list(inputs = sc, text = txt)
  }

  # The fleet tab: its markers are sent once, when the tab is first opened.
  apply_inputs(list()); LOG$calls <- list()
  session$setInputs(tab = "fleet"); session$elapse(400); session$flushReact()
  fleet_markers <- markers_by_group()

  for (sc in FLEET_SCENARIOS) {
    apply_inputs(c(list(tab = "fleet"), sc))
    outs <- lapply(FLEET_OUTPUTS, function(o) safe_out(output[[o]]))
    names(outs) <- FLEET_OUTPUTS
    results$fleet[[sc$name]] <<- list(inputs = sc, outputs = outs)
  }
  results$fleet_markers <<- fleet_markers

  results$static <<- list(grid_panel = safe_out(output$grid_panel),
                          sources_panel = safe_out(output$sources_panel))
})

json <- jsonlite::toJSON(results, auto_unbox = TRUE, na = "null", null = "null",
                         digits = I(17), dataframe = "columns", pretty = FALSE)
con <- file(OUT, open = "wb")
writeBin(charToRaw(enc2utf8(as.character(json))), con)
close(con)
cat(sprintf("golden.json: %d map, %d fleet, %d csv scenarios, %.0f KB\n",
            length(results$map), length(results$fleet), length(results$csv),
            file.size(OUT) / 1024))
