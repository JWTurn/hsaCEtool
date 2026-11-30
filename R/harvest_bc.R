# === BC cutblock harvest ------------------------------------------------------------
# Harvest history from BC's Harvested Areas of BC (Consolidated Cutblocks), an
# alternative to CanLaD (landscape: harvest: source: bc_cutblocks). The
# cutblocks are read once from the BC Data Catalogue with the bcdata package
# (no account needed), kept in one GeoPackage, then put onto the template grid
# one year at a time. The result has the same form as the CanLaD harvest
# history (cell number and year of each harvested 30 m cell), so the harvest
# layers and forest age resets use it unchanged. Every harvest of a cell is
# kept, as with CanLaD.

#' @title Date a BC Data Catalogue record was last changed
#' @description Used to decide whether the cutblocks need reading again: the
#'   download target depends on it, so a new release of the record reruns the
#'   download and everything after it.
#' @param record character. The record's id or web address.
#' @return character. The record's last-modified date.
#' @author Julie W. Turner
#' @export
bc_record_modified <- function(record) {
  need_bcdata()
  as.character(bcdata::bcdc_get_record(record)$metadata_modified)
}

#' @title Read BC cutblocks over the template
#' @description Reads the cutblocks whose outlines overlap the extent of
#'   `template` from the BC Data Catalogue (with `bcdata`), then passes them to
#'   [prep_cutblock_polygons()]. Needs internet; on a cluster, run it on a
#'   login node first.
#' @param record character. The record's id or web address (Harvested Areas of
#'   BC (Consolidated Cutblocks)).
#' @param template character. Raster whose extent sets the area read (the
#'   template with a margin).
#' @param crs character. Project coordinate system.
#' @param out character. GeoPackage to write.
#' @param year_column character. Column holding the harvest year.
#' @param keep_columns character. Other columns kept, if the record has them
#'   (e.g. the percent partial cut, for deciding later which harvest counts as
#'   stand-replacing).
#' @param modified character. Optional: the record's last-modified date from
#'   [bc_record_modified()]. Not used, only there so a new release reruns this step.
#' @return `out`.
#' @author Julie W. Turner
#' @export
download_bc_cutblocks <- function(
  record,
  template,
  crs,
  out,
  year_column = 'HARVEST_START_YEAR_CALENDAR',
  keep_columns = c('OPENING_ID', 'PERCENT_CLEARCUT', 'PERCENT_PARTIAL_CUT', 'DATA_SOURCE'),
  modified = NULL
) {
  need_bcdata()
  # the catalogue's coordinate system is BC Albers
  area <- sf::st_as_sfc(sf::st_bbox(terra::rast(template))) |>
    sf::st_transform(3005)
  bb <- as.numeric(sf::st_bbox(area))
  x <- bcdata::bcdc_query_geodata(record, crs = 3005) |>
    bcdata::filter(bcdata::BBOX(bb, crs = 'EPSG:3005')) |>
    bcdata::collect()
  prep_cutblock_polygons(x, crs, out, year_column, keep_columns)
}

#' @title Cutblock polygons with their year, in the project's coordinate system
#' @description Keeps the cutblocks with a harvest year, as column `year`, and
#'   the `keep_columns` they have, and writes them to one GeoPackage (layer
#'   `harvest`), so later steps only rerun when the cutblocks change.
#' @param x sf. Cutblock polygons, e.g. from the BC Data Catalogue.
#' @inheritParams download_bc_cutblocks
#' @return `out`.
#' @author Julie W. Turner
#' @export
prep_cutblock_polygons <- function(
  x,
  crs,
  out,
  year_column = 'HARVEST_START_YEAR_CALENDAR',
  keep_columns = c('OPENING_ID', 'PERCENT_CLEARCUT', 'PERCENT_PARTIAL_CUT', 'DATA_SOURCE')
) {
  if (!year_column %in% names(x)) {
    stop('The cutblocks have no column ', year_column, call. = FALSE)
  }
  reproducible::checkPath(dirname(out), create = TRUE)
  keep <- intersect(keep_columns, names(x))
  d <- sf::st_drop_geometry(x)[keep]
  d$year <- suppressWarnings(as.integer(sf::st_drop_geometry(x)[[year_column]]))
  blocks <- sf::st_sf(d, geometry = sf::st_geometry(x))
  blocks <- blocks[!is.na(blocks$year), ]
  blocks <- sf::st_zm(sf::st_transform(blocks, crs))
  sf::st_write(blocks, out, layer = 'harvest', delete_dsn = TRUE, quiet = TRUE)
  out
}

#' @title Years with cutblocks
#' @param blocks character. GeoPackage from [prep_cutblock_polygons()].
#' @return integer. The harvest years, in order.
#' @author Julie W. Turner
#' @export
cutblock_years <- function(blocks) {
  sort(unique(
    sf::st_read(blocks, query = 'SELECT DISTINCT year FROM harvest', quiet = TRUE)$year
  ))
}

#' @title Harvested 30 m cells for one year of cutblocks
#' @description Puts the cutblocks of `year` onto the template grid (a cell is
#'   harvested when its centre is inside a cutblock). Overlapping cutblocks of
#'   the same year give one row per cell.
#' @param blocks character. GeoPackage from [prep_cutblock_polygons()].
#' @param year integer. Harvest year.
#' @param template character. Template raster file (the one with a margin).
#' @return data.table with columns `cell` (cell number in `template`) and `year`.
#' @author Julie W. Turner
#' @export
cutblock_cells <- function(blocks, year, template) {
  empty <- data.table::data.table(cell = numeric(), year = integer())
  q <- sprintf('SELECT * FROM harvest WHERE year = %d', as.integer(year))
  x <- sf::st_read(blocks, query = q, quiet = TRUE)
  if (nrow(x) == 0) {
    return(empty)
  }
  vec <- tempfile(fileext = '.gpkg')
  ras <- tempfile(fileext = '.tif')
  on.exit(unlink(c(vec, ras)), add = TRUE)
  sf::st_write(x[, 'year'], vec, layer = 'h', quiet = TRUE)
  tr <- terra::rast(template)
  e <- as.vector(terra::ext(tr))
  sf::gdal_utils(
    'rasterize',
    vec,
    ras,
    options = c(
      '-l',
      'h',
      '-burn',
      '1',
      '-te',
      e[1],
      e[3],
      e[2],
      e[4],
      '-tr',
      terra::res(tr),
      '-ot',
      'Byte',
      '-init',
      '0',
      '-a_nodata',
      '0',
      '-co',
      'COMPRESS=DEFLATE',
      '-co',
      'TILED=YES'
    )
  )
  cells <- terra::cells(terra::rast(ras))
  if (length(cells) == 0) {
    return(empty)
  }
  data.table::data.table(cell = as.numeric(cells), year = rep(as.integer(year), length(cells)))
}

#' @title Stop unless bcdata is installed
#' @keywords internal
#' @noRd
need_bcdata <- function() {
  if (!requireNamespace('bcdata', quietly = TRUE)) {
    stop(
      'Reading BC cutblocks needs the bcdata package ',
      '(landscape: harvest: source: bc_cutblocks).',
      call. = FALSE
    )
  }
}
