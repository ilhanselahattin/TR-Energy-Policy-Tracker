# =============================================================================
# 07_build_web.R — export what the browser version of the atlas reads
# -----------------------------------------------------------------------------
# The Shiny app needs an R process behind it. The web version in web/ does the
# same filtering and drawing in the browser, with no server, no quota and no
# third-party request, so it can be published as static files (recepresearch.org,
# "araçlar"). It reads nothing but the JSON written here.
#
# WHAT IS EXPORTED, AND FROM WHERE
#
#   web/data/vocab.json   every label, colour and constant the interface uses,
#                         taken from app/global.R by sourcing it — not retyped.
#                         A relabelling in global.R reaches the web version on
#                         the next run of this script, and nowhere else.
#   web/data/*.json       the processed tables the app reads, column-oriented.
#   web/data/basemap.json province and neighbour outlines from Natural Earth,
#                         simplified. This replaces Esri's tile service: the web
#                         version must load nothing from another server.
#
# The app computes no pipeline step and neither does this script: it reshapes
# and copies. The one derived artefact is the basemap, and its recipe is here.
#
# NUMBERS are written in the shortest form that reads back as the same IEEE
# double (at most 17 significant digits). With fewer, a sum in JavaScript could
# differ from the same sum in R in the last place and round the other way at a
# display boundary; tests/web/ compares the two to the displayed digit.
#
# Usage (from the project root):
#   Rscript scripts/07_build_web.R            # write web/data/
#   Rscript scripts/07_build_web.R --check    # fail if web/data/ is stale
#
# The basemap needs data/raw/natural_earth/ (scripts/02_build_facilities.R
# downloads it). Without it the basemap is left as it is and the rest is
# still written, so a fresh clone can refresh the tables.
# =============================================================================

options(encoding = "UTF-8")

suppressPackageStartupMessages({
  library(jsonlite)
})

ARGS  <- commandArgs(trailingOnly = TRUE)
CHECK <- "--check" %in% ARGS

# --- locate the project, then load the app's own constants -------------------
find_root <- function(marker = "KARBON_ATLASI.md", max_up = 4) {
  path <- normalizePath(".", winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(path, marker))) return(path)
    parent <- dirname(path)
    if (identical(parent, path)) break
    path <- parent
  }
  stop("Run from inside the project (no KARBON_ATLASI.md found).", call. = FALSE)
}
ROOT <- find_root()
OUT  <- file.path(ROOT, "web", "data")

# global.R is sourced in its own environment, from app/, exactly as Shiny does.
# Everything below reads its objects through `g`, so it is visible at a glance
# which values come from the app.
g <- new.env()
local({
  old <- setwd(file.path(ROOT, "app"))
  on.exit(setwd(old))
  sys.source("global.R", envir = g, keep.source = FALSE)
})


# =============================================================================
# 1. JSON WRITING
# =============================================================================

# A named vector becomes an object ({"cement": "Çimento"}); jsonlite would
# otherwise drop the names and write a bare array.
named <- function(x) as.list(x)

to_json <- function(x) {
  txt <- as.character(jsonlite::toJSON(x, dataframe = "columns", na = "null",
                                       null = "null", auto_unbox = TRUE,
                                       digits = I(17), pretty = FALSE))
  # 17 digits round-trip but write 0.1 as 0.10000000000000001. Each long
  # number is replaced by the shortest form (15, 16 or 17 digits) that reads
  # back as the same double — the same value, about half the bytes.
  m <- gregexpr("-?[0-9]+\\.[0-9]{13,}(e[-+]?[0-9]+)?", txt)
  regmatches(txt, m) <- lapply(regmatches(txt, m), function(s) vapply(s, shortest, ""))
  txt
}

shortest <- function(s) {
  x <- as.numeric(s)
  for (d in 15:17) {
    out <- formatC(x, digits = d, format = "g")
    if (as.numeric(out) == x) return(trimws(out))
  }
  s
}

# Writes UTF-8 without BOM (KARBON_ATLASI.md §2) and returns the path, or, in
# --check mode, compares with the file on disk and records a difference.
STALE <- character(0)
write_out <- function(x, name) {
  path <- file.path(OUT, name)
  txt  <- enc2utf8(as.character(to_json(x)))
  if (CHECK) {
    old <- if (file.exists(path)) readChar(path, file.size(path), useBytes = TRUE) else ""
    Encoding(old) <- "UTF-8"
    if (!identical(old, txt)) STALE <<- c(STALE, name)
    return(invisible(path))
  }
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(txt), con)
  invisible(path)
}

# A data frame, column by column, keeping only the columns the web version
# reads. tibbles become plain data frames so jsonlite sees no class tricks.
cols <- function(df, keep) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  miss <- setdiff(keep, names(df))
  if (length(miss)) stop("Missing columns: ", paste(miss, collapse = ", "), call. = FALSE)
  df[keep]
}

if (!CHECK) dir.create(OUT, recursive = TRUE, showWarnings = FALSE)


# =============================================================================
# 2. VOCABULARY AND CONSTANTS — from app/global.R
# =============================================================================
# The choice lists keep their order and their counts as global.R built them,
# so the filter menus in the browser read exactly like the Shiny ones.

choice_list <- function(x) {
  # A named vector or a named list of named vectors -> [{label, value}] or
  # [{group, options: [...]}]
  if (is.list(x)) {
    lapply(names(x), function(grp)
      list(group = grp, options = choice_list(x[[grp]])))
  } else {
    unname(Map(function(lbl, val) list(label = lbl, value = val), names(x), unname(x)))
  }
}

vocab <- list(
  asset_class_labels  = named(g$ASSET_CLASS_LABELS),
  sector_labels       = named(g$SECTOR_LABELS),
  sector_colours      = named(g$SECTOR_COLOURS),
  sector_icons        = named(g$SECTOR_ICONS),
  liability_labels    = named(g$LIABILITY_LABELS),
  liability_short     = named(g$LIABILITY_SHORT),
  geocode_labels      = named(g$GEOCODE_LABELS),
  geocode_badge       = named(g$GEOCODE_BADGE),
  gas_labels          = named(g$GAS_LABELS),
  gas_colours         = named(g$GAS_COLOURS),
  value_type_labels   = named(g$VALUE_TYPE_LABELS),
  value_type_long     = named(g$VALUE_TYPE_LONG),
  route_labels        = named(g$ROUTE_LABELS),
  route_colours       = named(g$ROUTE_COLOURS),
  route_notes         = named(g$ROUTE_NOTES),
  fleet_labels        = named(g$FLEET_LABELS),
  fleet_colours       = named(g$FLEET_COLOURS),
  tl_labels           = named(g$TL_LABELS),
  tl_colours          = named(g$TL_COLOURS),
  tl_has_mw           = g$TL_HAS_MW,
  policy_category_labels  = named(g$POLICY_CATEGORY_LABELS),
  policy_category_colours = named(g$POLICY_CATEGORY_COLOURS),
  policy_value_type_labels = named(g$POLICY_VALUE_TYPE_LABELS),

  sector_choices   = choice_list(g$SECTOR_CHOICES_BY_CLASS),
  all_sectors      = g$ALL_SECTORS,
  province_choices = choice_list(g$PROVINCE_CHOICES),
  route_choices    = choice_list(g$ROUTE_CHOICES),

  release_by_gas   = named(g$RELEASE_BY_GAS),
  n_facilities     = g$N_FACILITIES,
  n_sites          = g$N_SITES,
  tr_ets_threshold_t = g$TR_ETS_THRESHOLD_T,

  panel_years      = g$PANEL_YEARS,
  panel_depth      = cols(g$PANEL_DEPTH, c("gas_basis", "year", "months_covered")),
  complete_years   = g$COMPLETE_YEARS,
  observed_years   = sort(g$OBSERVED_YEARS),
  default_year     = g$DEFAULT_YEAR,
  timeline_years   = g$TIMELINE_YEARS,
  timeline_default = g$TIMELINE_DEFAULT,

  map_bounds    = g$MAP_BOUNDS,
  map_min_zoom  = g$MAP_MIN_ZOOM,
  map_max_zoom  = g$MAP_MAX_ZOOM,
  map_zoom_snap = g$MAP_ZOOM_SNAP,
  icon_min_zoom = g$ICON_MIN_ZOOM
)
write_out(vocab, "vocab.json")


# =============================================================================
# 3. TABLES
# =============================================================================

write_out(cols(g$facilities, c(
  "facility_id", "facility_name_tr", "operator_name", "asset_class", "sector",
  "technology", "process_route", "cap_crude_kt", "cap_eaf_kt", "cap_bof_kt",
  "cap_clinker_mtpa", "clinker_substitution", "liability_class",
  "commissioning_year", "commissioning_source", "is_captive", "captive_industry",
  "gas_basis", "lat", "lon", "province_code", "province_name_tr", "nuts2_code",
  "nuts2_name_tr", "source_id", "geocode_quality")), "facilities.json")

write_out(cols(g$panel, c(
  "facility_id", "year", "status", "gas_basis", "emissions_reported_t",
  "production_activity", "activity_units", "emission_intensity",
  "months_covered", "confidence_emissions", "value_type", "vintage")), "panel.json")

write_out(cols(g$ownership_summary, c(
  "facility_id", "has_eu_parent", "has_eu_parent_certain", "has_foreign_parent",
  "has_foreign_parent_certain", "ownership_known")), "ownership_summary.json")

write_out(cols(g$ownership, c(
  "facility_id", "parent_name", "parent_hq_country", "share_pct_unreliable",
  "is_named_entity", "is_eu", "path_terminal_unknown")), "ownership.json")

write_out(cols(g$ownership_by_parent, c(
  "parent_name", "parent_hq_country", "facilities", "facilities_certain")),
  "ownership_by_parent.json")

write_out(cols(g$tr_ets_coverage, c(
  "facility_id", "year", "emissions_t", "above_threshold")), "tr_ets.json")

write_out(cols(g$grid_intensity, c(
  "year", "ember_g_per_kwh", "ct_reported_g_per_kwh", "ct_naive_g_per_kwh",
  "ct_coverage_share", "renewable_share")), "grid.json")

write_out(cols(g$fleet_renewables, c(
  "plant_name", "fuel_type", "capacity_mw", "units", "commissioning_year",
  "lat", "lon", "province_name_tr")), "fleet_renewables.json")

write_out(cols(g$fleet_timeline, c(
  "group", "year", "added_mw", "added_n", "cum_mw", "cum_n", "undated_n",
  "ember_total_gw")), "fleet_timeline.json")

write_out(cols(g$fleet_coverage, c("group", "n_total", "n_dated", "share")),
          "fleet_coverage.json")

write_out(cols(g$policy_events, c(
  "id", "date", "granularity", "year", "x", "category", "value_type",
  "title_tr", "summary_tr", "source_url", "derived_from")), "policy_events.json")


# The sector symbols are the app's own files (app/www/icons/), copied so web/
# can be published on its own. test-palette.R already ties their disc colours
# to SECTOR_COLOURS; copying keeps that guarantee for the web version.
ICON_SRC <- file.path(ROOT, "app", "www", "icons")
ICON_OUT <- file.path(ROOT, "web", "icons")
for (f in list.files(ICON_SRC, pattern = "\\.svg$")) {
  src <- file.path(ICON_SRC, f); dst <- file.path(ICON_OUT, f)
  if (CHECK) {
    if (!file.exists(dst) || !identical(readBin(src, "raw", file.size(src)),
                                        readBin(dst, "raw", file.size(dst))))
      STALE <- c(STALE, file.path("icons", f))
  } else {
    dir.create(ICON_OUT, showWarnings = FALSE)
    file.copy(src, dst, overwrite = TRUE)
  }
}


# =============================================================================
# 4. BASEMAP — Natural Earth, simplified
# =============================================================================
# Esri's tiles are the one thing the Shiny map loads from another server, and
# the web version must load nothing from anywhere else. What the tiles gave the
# reader was a ground to read position against: coastlines, the country's
# shape, province borders, place names. Natural Earth admin-1 — already this
# project's source for province assignment, and public domain — gives all of
# that at a fraction of the weight.
#
# Simplified in a metric projection (Web Mercator, which is also what the map
# draws in), so the tolerance is in metres everywhere rather than in degrees,
# which shrink towards the north. 600 m keeps every province recognisable at the
# atlas's closest zoom; neighbours, drawn only as context, take 2.5 km.

NE_SHP <- file.path(ROOT, "data", "raw", "natural_earth",
                    "ne_10m_admin_1_states_provinces.shp")

if (file.exists(NE_SHP) && requireNamespace("sf", quietly = TRUE)) {
  suppressPackageStartupMessages(library(sf))
  old_s2 <- sf::sf_use_s2(FALSE)       # planar clipping of a lon/lat box
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)

  ne <- sf::st_read(NE_SHP, quiet = TRUE, options = "ENCODING=UTF-8")

  # The drawable window: the map's pan limit (global.R) with room to spare,
  # so the edge of the data never shows as a cut line at the edge of the map.
  b   <- g$MAP_BOUNDS
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = b$lng1 - 6, ymin = b$lat1 - 4,
                                      xmax = b$lng2 + 6, ymax = b$lat2 + 4),
                                    crs = 4326))

  simplify_m <- function(x, tol) {
    x |> sf::st_transform(3857) |>
      sf::st_simplify(preserveTopology = TRUE, dTolerance = tol) |>
      sf::st_transform(4326)
  }

  # Polygons as flat [lon, lat, lon, lat, ...] rings, three decimals (~100 m,
  # finer than the 600 m simplification). Holes are kept as further rings and
  # drawn with the even-odd rule.
  rings_of <- function(geom) {
    out <- list()
    for (poly in sf::st_cast(sf::st_sfc(geom), "POLYGON")) {
      for (ring in poly) {
        if (nrow(ring) < 4) next
        out[[length(out) + 1]] <- as.vector(t(round(ring[, 1:2], 3)))
      }
    }
    out
  }

  tr <- ne[ne$adm0_a3 == "TUR", c("iso_3166_2", "name_tr", "name")]
  tr <- simplify_m(tr, 600)
  label_pt <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(tr)))

  provinces <- lapply(seq_len(nrow(tr)), function(i) list(
    code  = as.integer(sub("^TR-", "", tr$iso_3166_2[i])),
    name  = enc2utf8(tr$name_tr[i]),
    label = round(unname(label_pt[i, 1:2]), 3),
    rings = rings_of(sf::st_geometry(tr)[[i]])
  ))
  provinces <- provinces[order(vapply(provinces, `[[`, 0L, "code"))]

  # Neighbours: every other admin-1 unit in the window, dissolved to its
  # country and clipped to the window. Names are not drawn — the atlas is
  # about Türkiye and foreign place names would compete with its own.
  nb <- ne[ne$adm0_a3 != "TUR", "adm0_a3"]
  nb <- nb[lengths(sf::st_intersects(nb, box)) > 0, ]
  nb <- suppressWarnings(sf::st_intersection(sf::st_make_valid(nb), box))
  nb <- stats::aggregate(nb, by = list(a3 = nb$adm0_a3), FUN = function(x) x[1])
  nb <- simplify_m(nb, 2500)
  neighbours <- lapply(seq_len(nrow(nb)), function(i) list(
    a3 = nb$a3[i], rings = rings_of(sf::st_geometry(nb)[[i]])))
  neighbours <- Filter(function(n) length(n$rings) > 0, neighbours)

  write_out(list(
    source = "Made with Natural Earth (naturalearthdata.com), public domain. ne_10m_admin_1_states_provinces, simplified by scripts/07_build_web.R.",
    provinces = provinces,
    neighbours = neighbours
  ), "basemap.json")
} else {
  message("Basemap skipped: ", if (!file.exists(NE_SHP)) NE_SHP else "package sf",
          " not available. web/data/basemap.json is left as it is.")
}


# =============================================================================
# 5. RESULT
# =============================================================================
if (CHECK) {
  if (length(STALE)) {
    stop("web/data is stale — rerun Rscript scripts/07_build_web.R. Differs: ",
         paste(STALE, collapse = ", "), call. = FALSE)
  }
  cat("web/data is current.\n")
} else {
  f <- list.files(OUT, full.names = TRUE)
  cat(sprintf("web/data: %d files, %.0f KB\n", length(f), sum(file.size(f)) / 1024))
}
