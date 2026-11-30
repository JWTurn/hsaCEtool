# === BC VRI releases ------------------------------------------------------------------------
# Several releases of the BC Vegetation Resources Inventory (VRI) rank 1 layer, each put on
# the 30 m grid once, for the tree species and stand age builders: which release describes a
# stand in a year depends on the cell's next harvest or fire (see next_event()). A release
# labelled R shows the landscape as of about R - 1 (`landscape: species: vri: asof_lag`).
# Releases are listed in `landscape: species: vri: releases:`, each with an inputs-table row;
# adding a release (e.g. a new yearly one) adds its own targets and leaves the others as they
# are.

#' @title The VRI releases listed in the settings
#' @description Checks `landscape: species: vri: releases:` and returns one row per release,
#'   oldest first.
#' @param vri named list. `landscape: species: vri:`, with the inputs table applied (each
#'   release then has a `url` or `path`, and maybe a `target_file`).
#' @return data.table with columns `year` (the release's label), `asof` (the year it shows,
#'   `year - asof_lag`), `source` (its path, or else its url), `target_file` and `layer` (NA
#'   where not given). No rows if no releases are listed.
#' @author Julie W. Turner
#' @export
vri_releases <- function(vri) {
  out <- data.table::data.table(
    year = integer(),
    asof = integer(),
    source = character(),
    target_file = character(),
    layer = character()
  )
  rel <- vri$releases
  if (!length(rel)) {
    return(out)
  }
  lag <- vri$asof_lag %||% 1L
  if (length(lag) != 1 || is.na(lag) || !is.numeric(lag) || lag < 0) {
    stop('landscape: species: vri: asof_lag must be a number of years (0 or more)', call. = FALSE)
  }
  one <- function(r, i) {
    yr <- suppressWarnings(as.integer(r$year))
    if (length(yr) != 1 || is.na(yr)) {
      stop('landscape: species: vri: releases: entry ', i, ' needs a year', call. = FALSE)
    }
    src <- r$path %||% r$url
    if (is.null(src)) {
      stop(
        'landscape: species: vri: releases: ',
        yr,
        ' needs an input (a row of the inputs table), a url or a path',
        call. = FALSE
      )
    }
    data.table::data.table(
      year = yr,
      source = src,
      target_file = r$target_file %||% NA_character_,
      layer = r$layer %||% NA_character_
    )
  }
  rows <- data.table::rbindlist(purrr::imap(unname(rel), one))
  if (anyDuplicated(rows$year)) {
    stop(
      'landscape: species: vri: releases: a year is listed twice: ',
      paste(unique(rows$year[duplicated(rows$year)]), collapse = ', '),
      call. = FALSE
    )
  }
  rows[, asof := year - as.integer(lag)]
  data.table::setcolorder(rows, names(out))
  data.table::setorder(rows, year)
  rows[]
}

#' @title Read one VRI release over a template
#' @description Reads the polygons of one VRI release that overlap the extent of `template`
#'   (see [read_vri_species()]), with the default columns of [read_vri_species()]: species
#'   and percents, crown closure, age, projection date, photo year, age source, BEC zone and
#'   land class.
#' @param source character. Path or web address of the release (zipped file geodatabase).
#' @param year integer. The release's label (e.g. 2025). Used, for a web address in BC's
#'   `current/` folder, to find the release once BC has moved it to its own folder.
#' @param template character. Raster whose extent sets the area read (the template with a
#'   margin).
#' @param out_file character. GeoPackage to write.
#' @param target_file,layer character or NA. As in [read_vri_species()]; NA: found from the
#'   source.
#' @param cache character. Folder for the download.
#' @return `out_file`.
#' @author Julie W. Turner
#' @export
read_vri_release <- function(
  source,
  year,
  template,
  out_file,
  target_file = NA,
  layer = NA,
  cache = 'inputs'
) {
  r <- terra::rast(template)
  area <- terra::as.polygons(terra::ext(r), crs = terra::crs(r))
  na_null <- function(x) if (is.null(x) || is.na(x)) NULL else x
  read_vri_species(
    source,
    area,
    out_file,
    target_file = na_null(target_file),
    layer = na_null(layer),
    cache = cache,
    release = year
  )
}

#' @title Put one VRI release on the grid
#' @description Writes two files: a raster of polygon IDs (`FEATURE_ID`) on the template, each
#'   cell taking the polygon that covers its centre (0 where none does), and a table of the
#'   polygons' attributes, as in the release: BC species codes and percents, not yet matched
#'   to model species (the species builder does that, with the species crosswalk). Only
#'   polygons covering at least one cell are kept in the table.
#' @param polygons character. GeoPackage from [read_vri_release()].
#' @param year integer. The release's label, used in the file names.
#' @param template character. Template raster (the one with a margin, as the harvest and fire
#'   histories use).
#' @param out_dir character. Folder to write to.
#' @return character. `vri_<year>_id.tif` and `vri_<year>_polygons.parquet`.
#' @author Julie W. Turner
#' @export
vri_release_grid <- function(polygons, year, template, out_dir) {
  reproducible::checkPath(out_dir, create = TRUE)
  out <- file.path(out_dir, sprintf(c('vri_%d_id.tif', 'vri_%d_polygons.parquet'), year))
  v <- sf::st_read(polygons, quiet = TRUE)
  if (!'FEATURE_ID' %in% names(v)) {
    stop('VRI release ', year, ' has no FEATURE_ID column', call. = FALSE)
  }
  if (anyNA(v$FEATURE_ID) || any(v$FEATURE_ID <= 0) || anyDuplicated(v$FEATURE_ID)) {
    stop(
      'VRI release ',
      year,
      ': FEATURE_ID must be positive and different for each polygon',
      call. = FALSE
    )
  }
  tr <- terra::rast(template)
  vec <- tempfile(fileext = '.gpkg')
  on.exit(unlink(vec), add = TRUE)
  sf::st_write(
    sf::st_transform(v[, 'FEATURE_ID'], terra::crs(tr)),
    vec,
    layer = 'vri',
    quiet = TRUE
  )
  e <- as.vector(terra::ext(tr))
  sf::gdal_utils(
    'rasterize',
    vec,
    out[1],
    options = c(
      '-l',
      'vri',
      '-a',
      'FEATURE_ID',
      '-te',
      e[1],
      e[3],
      e[2],
      e[4],
      '-tr',
      terra::res(tr),
      '-ot',
      'Int32',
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
  u <- terra::unique(terra::rast(out[1]))
  ids <- if (is.null(u) || !nrow(u)) integer() else u[[1]]
  tab <- data.table::as.data.table(sf::st_drop_geometry(v))
  tab <- tab[FEATURE_ID %in% ids]
  data.table::setkey(tab, FEATURE_ID)
  nanoparquet::write_parquet(tab, out[2])
  out
}

#' @title Download a VRI release, checking the address first
#' @description BC keeps the newest release in a `current/` folder and moves it to a folder
#'   named by its year when the next one comes out. If `url` is in `current/` and no longer
#'   answers, the same file is looked for in the `<release>/` folder. Stops with a message,
#'   and nothing downloaded, if neither answers.
#' @param url character. Web address of the zipped release.
#' @param dest character. File to write.
#' @param release integer or NULL. The release's label.
#' @return `dest`.
#' @keywords internal
#' @noRd
download_vri <- function(url, dest, release = NULL) {
  tries <- url
  if (!is.null(release) && grepl('/current/', url, fixed = TRUE)) {
    tries <- c(url, sub('/current/', paste0('/', release, '/'), url, fixed = TRUE))
  }
  for (u in tries) {
    if (url_answers(u)) {
      download_parallel(u, dest)
      return(dest)
    }
  }
  stop(
    'Could not find the VRI release',
    if (!is.null(release)) paste0(' ', release),
    ' at ',
    paste(tries, collapse = ' or '),
    '. BC moves each release into a folder named by its year when the next one comes out,',
    ' and the file name may change: look in the dataset folder and set the release\'s url',
    ' in the inputs table.',
    call. = FALSE
  )
}

#' @title Whether a web address answers with a file
#' @param url character.
#' @return logical. TRUE for status 200.
#' @keywords internal
#' @noRd
url_answers <- function(url) {
  h <- curl::new_handle(nobody = TRUE, followlocation = TRUE, connecttimeout = 60)
  res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
  !is.null(res) && res$status_code == 200
}
