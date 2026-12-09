# === Disturbance sources read file by file ---------------------------------------------
# For big sources, and sources with one snapshot per year (e.g. the CHIP and CWS cumulative
# disturbance layers): each file (or yearly snapshot) is read by its own target, which
# depends only on that file and the settings that say how to read it. Sorting the features
# into categories (rules, crosswalks, filter, shift, clip) is a separate, quicker step, so
# changing a rule, or adding a year, does not read the files again. Used for a source with
# `read_each_file: true`, or with any `yearly` file; other sources are read as before, by
# prep_disturbance_features().

#' @title Split a source's yearly files into one entry per year
#' @description For sources that come as one snapshot per year, each showing
#'   every feature built up to that year (e.g. the CHIP and CWS cumulative
#'   disturbance layers). A file with `yearly: {from, to, field}` becomes one
#'   entry for each year from `from` to `to`, with `{year}` in its `file` and
#'   `layer` replaced by the year, reading only the features whose `field`
#'   equals that year (in the first year, those up to it). So each feature is
#'   taken from the first snapshot that shows it, before later disturbance
#'   can hide it. Each entry keeps the file's other settings, plus `yearly_of`
#'   (the file name as written, which the features and summary record) and
#'   `yearly_year`.
#' @param dcfg named list. `landscape: disturbance:`.
#' @return `dcfg`, with the yearly files split.
#' @author Julie W. Turner
#' @export
expand_yearly_files <- function(dcfg) {
  for (nm in names(dcfg$sources)) {
    files <- dcfg$sources[[nm]]$files
    if (!any(purrr::map_lgl(files, function(f) !is.null(f$yearly)))) {
      next
    }
    dcfg$sources[[nm]]$files <- unlist(
      purrr::map(files, function(f) {
        yr <- f$yearly
        if (is.null(yr)) {
          return(list(f))
        }
        from <- suppressWarnings(as.integer(yr$from))
        to <- suppressWarnings(as.integer(yr$to))
        field <- yr$field
        if (length(from) != 1 || length(to) != 1 || is.na(from) || is.na(to) || to < from) {
          stop(nm, ': ', f$file, ': yearly needs years from and to (from <= to)', call. = FALSE)
        }
        if (!is.character(field) || length(field) != 1) {
          stop(nm, ': ', f$file, ': yearly needs the field holding the year', call. = FALSE)
        }
        if (!grepl('{year}', paste(f$file, f$layer %||% ''), fixed = TRUE)) {
          stop(nm, ': ', f$file, ': yearly needs {year} in file or layer', call. = FALSE)
        }
        purrr::map(from:to, function(y) {
          g <- f
          g$yearly <- NULL
          g$yearly_of <- f$file
          g$yearly_year <- y
          g$file <- gsub('{year}', y, f$file, fixed = TRUE)
          if (!is.null(f$layer)) {
            g$layer <- gsub('{year}', y, f$layer, fixed = TRUE)
          }
          cond <- sprintf('"%s" %s %d', field, if (y == from) '<=' else '=', y)
          g$sql_where <- if (is.null(f$sql_where)) {
            cond
          } else {
            sprintf('(%s) AND %s', f$sql_where, cond)
          }
          g
        })
      }),
      recursive = FALSE
    )
  }
  dcfg
}

#' @title Is a disturbance source read file by file?
#' @param src named list. The source's settings.
#' @return logical: `read_each_file` if set, else whether any file is yearly
#'   (after [expand_yearly_files()], has `yearly_of`).
#' @keywords internal
#' @noRd
reads_each_file <- function(src) {
  if (!is.null(src$read_each_file)) {
    return(isTRUE(src$read_each_file))
  }
  any(purrr::map_lgl(src$files, function(f) !is.null(f$yearly_of) || !is.null(f$yearly)))
}

#' @title Short names for a source's files, for target names
#' @param files list. The source's `files` (after [expand_yearly_files()]).
#' @return character, one unique name per file: the file name without its
#'   extension (and `{year}`), then the layer or the year if any.
#' @keywords internal
#' @noRd
disturbance_file_labels <- function(files) {
  clean <- function(x) gsub('^_+|_+$', '', gsub('[^A-Za-z0-9]+', '_', x))
  lab <- purrr::map_chr(files, function(f) {
    base <- tools::file_path_sans_ext(basename(sub(
      '{year}',
      '',
      f$yearly_of %||% f$file,
      fixed = TRUE
    )))
    extra <- if (!is.null(f$yearly_year)) {
      f$yearly_year
    } else if (!is.null(f$layer)) {
      f$layer
    } else {
      ''
    }
    clean(paste(base, extra, sep = '_'))
  })
  dup <- duplicated(lab) | duplicated(lab, fromLast = TRUE)
  lab[dup] <- paste(lab[dup], seq_along(lab)[dup], sep = '_')
  lab
}

#' @title One file of a disturbance source, from its downloaded (or local) files
#' @description A step of its own, so that the file's reading target reruns
#'   only when this file changes, not when another file of the source is added
#'   or changed.
#' @param files character. From [download_disturbance()] or [local_disturbance()].
#' @param file character. The file wanted (a file name, or a folder such as a
#'   file geodatabase).
#' @return character. The file, with its shapefile companions.
#' @author Julie W. Turner
#' @export
pick_disturbance_file <- function(files, file) {
  path <- unique(files[basename(files) == basename(file)])
  if (length(path) != 1) {
    stop(file, ' was not downloaded', call. = FALSE)
  }
  with_sidecars(path)
}

#' @title Read one file (or layer) of a disturbance source
#' @description Reads the features overlapping `template` (the area distances
#'   are measured over), with all their columns, in the file's own coordinate
#'   system, and writes them to a GeoPackage. Nothing is sorted or moved here
#'   (see [sort_disturbance_features()]).
#' @param path character. The file, from [pick_disturbance_file()] (the first
#'   element is read).
#' @param fs named list. How to read it: `file`, and optionally `layer` (default
#'   the first), `crs` (when the file has none), `sql_where` (a condition in
#'   SQL, e.g. `"YEAR" = 2010`: only matching features are read, by GDAL) and
#'   `organize_polygons` (`skip` or `only_ccw`: trust the file's order of
#'   polygon parts instead of checking them; much faster for huge dissolved
#'   multipolygons; GDAL's OGR_ORGANIZE_POLYGONS).
#' @param template character. Raster whose extent sets the area kept.
#' @param out character. GeoPackage to write.
#' @return `out`, with layer "features".
#' @author Julie W. Turner
#' @export
read_disturbance_file <- function(path, fs, template, out) {
  reproducible::checkPath(dirname(out), create = TRUE)
  path <- path[1]
  lyr <- sf::st_layers(path)
  i <- 1L
  if (!is.null(fs$layer)) {
    i <- match(fs$layer, lyr$name)
    if (is.na(i)) {
      stop(fs$file, ': no layer "', fs$layer, '"', call. = FALSE)
    }
  }
  geom <- tolower(lyr$geomtype[[i]][1])
  # read curved geometries (e.g. MULTISURFACE) as ordinary lines or polygons
  type <- if (grepl('polygon|surface', geom)) {
    6
  } else if (grepl('line|curve', geom)) {
    5
  } else {
    0
  }
  src_crs <- fs$crs %||% lyr$crs[[i]]
  e <- unname(as.vector(terra::ext(terra::rast(template))))
  box <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = e[1], ymin = e[3], xmax = e[2], ymax = e[4]),
    crs = terra::crs(terra::rast(template))
  ))
  area <- sf::st_transform(sf::st_segmentize(box, 1000), src_crs)
  if (!is.null(fs$organize_polygons)) {
    op <- toupper(fs$organize_polygons)
    if (!op %in% c('SKIP', 'ONLY_CCW', 'DEFAULT')) {
      stop(fs$file, ': organize_polygons must be skip, only_ccw or default', call. = FALSE)
    }
    old <- Sys.getenv('OGR_ORGANIZE_POLYGONS', unset = NA)
    Sys.setenv(OGR_ORGANIZE_POLYGONS = op)
    on.exit(
      if (is.na(old)) {
        Sys.unsetenv('OGR_ORGANIZE_POLYGONS')
      } else {
        Sys.setenv(OGR_ORGANIZE_POLYGONS = old)
      },
      add = TRUE
    )
  }
  x <- if (is.null(fs$sql_where)) {
    sf::st_read(
      path,
      layer = lyr$name[i],
      wkt_filter = sf::st_as_text(area),
      type = type,
      quiet = TRUE
    )
  } else {
    sf::st_read(
      path,
      query = sprintf('SELECT * FROM "%s" WHERE %s', lyr$name[i], fs$sql_where),
      wkt_filter = sf::st_as_text(area),
      type = type,
      quiet = TRUE
    )
  }
  if (is.na(sf::st_crs(x))) {
    sf::st_crs(x) <- src_crs
  }
  # heights and measures (Z, M) are not used, and GEOS cannot measure XYM geometries
  x <- sf::st_zm(x)
  unlink(out)
  sf::st_write(x, out, layer = 'features', quiet = TRUE)
  # the kind of geometry read (lines or polygons), kept even when no feature is left
  sf::st_write(data.frame(type = type), out, layer = 'read_type', quiet = TRUE)
  out
}

#' @title Sort a source's features, read file by file, into categories
#' @description As [prep_disturbance_features()], for a source whose files were
#'   each read by [read_disturbance_file()]: adds columns from a lookup table,
#'   keeps the features the file's `filter` keeps, moves those its `shift`
#'   moves, clips to its `clip` area, gives each feature its category, subtype
#'   and year, and writes them, in `crs`, to one GeoPackage with the same
#'   layers ("disturbance" and "summary"). Features of a yearly file record
#'   the file name as written in the settings.
#' @param read character. From [read_disturbance_file()], one per file of
#'   `src`, in the same order.
#' @param src named list. The source's settings (see [prep_disturbance_features()]).
#' @inheritParams prep_disturbance_features
#' @return `out`.
#' @author Julie W. Turner
#' @export
sort_disturbance_features <- function(read, src, lookups, crs, out, areas = list()) {
  if (length(read) != length(src$files)) {
    stop('sort_disturbance_features: one read file per file of the source', call. = FALSE)
  }
  reproducible::checkPath(dirname(out), create = TRUE)
  extra <- unique(unlist(purrr::map(src$files, function(f) f$keep)))
  parts <- purrr::map2(src$files, read, function(fs, rf) {
    fs$file <- fs$yearly_of %||% fs$file
    x <- sf::st_read(rf, layer = 'features', quiet = TRUE)
    type <- sf::st_read(rf, layer = 'read_type', quiet = TRUE)$type[1]
    d <- data.table::as.data.table(sf::st_drop_geometry(x))
    if (!is.null(fs$lookup)) {
      d <- add_lookup(d, fs$lookup, lookups, fs$file)
    }
    if (!is.null(fs$filter)) {
      kept <- rule_hits(d, fs$filter, fs$file, 'filter')
      x <- x[kept, ]
      d <- d[kept]
    }
    if (!is.null(fs$shift)) {
      s <- fs$shift
      if (!is.numeric(s$dx) || !is.numeric(s$dy)) {
        stop(fs$file, ': shift needs numbers dx and dy', call. = FALSE)
      }
      moved <- rule_hits(d, s, fs$file, 'shift')
      g <- sf::st_geometry(x)
      g[moved] <- sf::st_set_crs(g[moved] + c(s$dx, s$dy), sf::st_crs(g))
      sf::st_geometry(x) <- g
    }
    if (!is.null(fs$clip)) {
      sf::st_geometry(x) <- clip_features(sf::st_geometry(x), fs$clip, areas, fs$file, type)
    }
    category <- disturbance_category(d, fs)
    subtype <- disturbance_subtype(d, fs, attr(category, 'rule'))
    year <- feature_year(d, unlist(fs$year), fs$file)
    geom <- sf::st_transform(sf::st_geometry(x), crs)
    full <- !sf::st_is_empty(geom)
    keep <- !is.na(category) & category != 'drop' & full
    feats <- sf::st_sf(
      category = category[keep],
      subtype = subtype[keep],
      year = year[keep],
      file = rep(fs$file, sum(keep)),
      geometry = geom[keep]
    )
    for (k in extra) {
      feats[[k]] <- if (k %in% names(d)) {
        as.character(d[[k]])[keep]
      } else {
        rep(NA_character_, sum(keep))
      }
    }
    list(
      features = feats,
      summary = summarize_feature_types(
        d[full],
        fs,
        category[full],
        year[full],
        geom[full],
        subtype[full]
      )
    )
  })
  feats <- purrr::reduce(purrr::map(parts, 'features'), rbind)
  # one summary row per file (as written), type, category and subtype, over a yearly file's years
  sm <- data.table::rbindlist(purrr::map(parts, 'summary'))
  sum_na <- function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
  sm <- sm[,
    .(
      features = sum(features),
      length_km = sum_na(length_km),
      area_km2 = sum_na(area_km2),
      no_year = sum(no_year),
      first_year = if (all(is.na(first_year))) NA_integer_ else min(first_year, na.rm = TRUE),
      last_year = if (all(is.na(last_year))) NA_integer_ else max(last_year, na.rm = TRUE)
    ),
    by = .(file, type, category, subtype)
  ][order(file, category, subtype, type)]
  unlink(out)
  sf::st_write(feats, out, layer = 'disturbance', quiet = TRUE)
  sf::st_write(sm, out, layer = 'summary', quiet = TRUE)
  out
}
