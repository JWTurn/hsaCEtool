# === Road builder ------------------------------------------------------------------
# Roads from lines drawn on the road's centre (e.g. BC Integrated Roads), dated by
# road strips from yearly snapshots (e.g. CHIP or CWS, which draw roads as
# polygons about 100 m wide), plus strips with no line nearby, thinned to
# centrelines. Settings: landscape: disturbance: road_builder:.

#' @title Build roads from lines dated by strips
#' @description For one category (e.g. road):
#'   1. the strips' features of that category are put onto `template`'s grid,
#'      the earliest year in each cell (as [disturbance_cells()]);
#'   2. the lines' features of that category are cut into pieces of about
#'      `piece_m`; each piece takes the most common strip year within
#'      `match_m` (ties: the earliest), so a road extended over the years can
#'      take different years along its length;
#'   3. a piece with no strip within `match_m` is kept only if its line meets
#'      one of the `unmatched_keep` conditions (the first that matches names it
#'      in `how`), with the line's own year (none: every year);
#'   4. strip cells farther than `match_m` from every line are made into
#'      polygons (pieces of at least `min_strip_cells` cells) and thinned to
#'      centrelines ([centerline::cnt_skeleton()]), with the strip's year,
#'      tile by tile (`tile_m`).
#'   The result is one GeoPackage like a source's features, which the
#'   category's layers use instead of the lines' and strips' features of that
#'   category.
#' @param lines character. Features file of the lines' source
#'   ([sort_disturbance_features()] or [prep_disturbance_features()]).
#' @param strips character. Features files of the strips' sources.
#' @param template character. Raster giving the grid (the template with a margin).
#' @param rb named list. `landscape: disturbance: road_builder:`: `category`,
#'   `piece_m`, `match_m`, `unmatched_keep` (list of conditions, each with
#'   `where` and/or `match` as in a rule, and `how`), `min_strip_cells`,
#'   `tile_m`, `keep` (the skeleton's simplification, see
#'   [centerline::cnt_skeleton()]).
#' @param out character. GeoPackage to write.
#' @return `out`, with layers "disturbance" (category, subtype and `how`:
#'   strip_year, the name of an unmatched_keep condition, or strip_only;
#'   year; file "road_builder") and "summary" (length by how).
#' @author Julie W. Turner
#' @export
build_roads <- function(lines, strips, template, rb, out) {
  category <- rb$category %||% 'road'
  piece_m <- as.numeric(rb$piece_m %||% 50)
  match_m <- as.numeric(rb$match_m %||% 100)
  tmp <- tempfile('roads_')
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  strip_r <- terra::rast(burn_category_years(
    strips,
    category,
    template,
    file.path(tmp, 'strips.tif')
  ))
  ln <- read_category_lines(lines, category)
  # 2-3: pieces of the lines, in chunks of lines
  chunks <- split(seq_len(nrow(ln)), ceiling(seq_len(nrow(ln)) / 20000))
  pieces <- purrr::map(chunks, function(i) {
    p <- line_pieces(sf::st_geometry(ln)[i], piece_m)
    if (is.null(p)) {
      return(NULL)
    }
    yr <- piece_strip_years(p$geom, strip_r, match_m)
    attrs <- data.table::as.data.table(sf::st_drop_geometry(ln[i, ]))[p$table$line]
    how <- ifelse(is.na(yr), NA_character_, 'strip_year')
    year <- ifelse(yr %in% 1L, NA_integer_, yr)
    for (cond in rb$unmatched_keep) {
      hit <- is.na(how) & rule_hits(attrs, cond, 'road_builder', 'unmatched_keep')
      how[hit] <- cond$how %||% 'unmatched'
      year[hit] <- attrs$year[hit]
    }
    keep <- !is.na(how)
    v <- p$geom[keep]
    v$category <- category
    v$subtype <- how[keep]
    v$year <- as.integer(year[keep])
    v$file <- 'road_builder'
    v$how <- how[keep]
    v
  })
  pieces <- Filter(Negate(is.null), pieces)
  # 4: strips with no line within match_m, thinned to centrelines
  centre <- strip_centrelines(strip_r, ln, rb, category)
  # unnamed: rbind() would take named SpatVectors as its other arguments
  all <- unname(c(pieces, if (!is.null(centre)) list(centre)))
  feats <- if (length(all)) do.call(rbind, all) else NULL
  unlink(out)
  if (is.null(feats) || nrow(feats) == 0) {
    feats <- sf::st_sf(
      category = character(),
      subtype = character(),
      year = integer(),
      file = character(),
      how = character(),
      geometry = sf::st_sfc(crs = terra::crs(strip_r))
    )
    sf::st_write(feats, out, layer = 'disturbance', quiet = TRUE)
  } else {
    terra::writeVector(feats, out, layer = 'disturbance', overwrite = TRUE)
  }
  sm <- road_summary(sf::st_read(out, layer = 'disturbance', quiet = TRUE))
  sf::st_write(sm, out, layer = 'summary', quiet = TRUE, append = FALSE)
  out
}

#' @title A category's features, as single lines
#' @param file character. Features file.
#' @param category character.
#' @return sf of LINESTRINGs with the file's columns.
#' @keywords internal
#' @noRd
read_category_lines <- function(file, category) {
  q <- sprintf("SELECT * FROM disturbance WHERE category = '%s'", gsub("'", "''", category))
  x <- sf::st_read(file, query = q, quiet = TRUE)
  x <- sf::st_zm(x)
  x <- x[sf::st_is(x, c('LINESTRING', 'MULTILINESTRING')), ]
  suppressWarnings(sf::st_cast(sf::st_cast(x, 'MULTILINESTRING'), 'LINESTRING'))
}

#' @title Cut lines into pieces of about the same length
#' @description Each line is cut into `round(length / len)` equal pieces (at
#'   least one).
#' @param g sfc of LINESTRINGs.
#' @param len numeric. Piece length (m).
#' @return list: `table` (line, piece, from, to: distances along the line) and
#'   `geom` (SpatVector of lines, one per row of `table`); NULL if no line has
#'   a length.
#' @keywords internal
#' @noRd
line_pieces <- function(g, len) {
  xy <- sf::st_coordinates(g)
  dt <- data.table::data.table(line = xy[, 'L1'], x = xy[, 'X'], y = xy[, 'Y'])
  dt[, s := c(0, cumsum(sqrt(diff(x)^2 + diff(y)^2))), by = line]
  lens <- dt[, .(total = max(s)), by = line][total > 0]
  if (nrow(lens) == 0) {
    return(NULL)
  }
  tab <- lens[,
    {
      n <- max(1L, round(total / len))
      b <- seq(0, total, length.out = n + 1)
      .(piece = seq_len(n), from = b[-(n + 1)], to = b[-1])
    },
    by = line
  ]
  pts <- dt[tab, on = .(line), allow.cartesian = TRUE][,
    {
      ends <- c(from[1], to[1])
      inside <- s > from[1] & s < to[1]
      .(
        x = c(
          stats::approx(s, x, ends[1], ties = 'ordered')$y,
          x[inside],
          stats::approx(s, x, ends[2], ties = 'ordered')$y
        ),
        y = c(
          stats::approx(s, y, ends[1], ties = 'ordered')$y,
          y[inside],
          stats::approx(s, y, ends[2], ties = 'ordered')$y
        )
      )
    },
    by = .(line, piece)
  ]
  pts[, id := .GRP, by = .(line, piece)]
  geom <- terra::vect(
    as.matrix(pts[, .(id, part = 1, x, y)]),
    type = 'lines',
    crs = sf::st_crs(g)$wkt
  )
  list(table = tab, geom = geom)
}

#' @title Most common strip year near each piece
#' @param geom SpatVector of lines.
#' @param strip_r SpatRaster. Strip years (0 = none, 1 = no year).
#' @param match_m numeric. Distance (m).
#' @return integer, one per piece: the most common value of the strip cells
#'   within `match_m` (ties: the smallest, so 1 = no year wins ties), NA where
#'   there is none.
#' @keywords internal
#' @noRd
piece_strip_years <- function(geom, strip_r, match_m) {
  e <- data.table::as.data.table(terra::extract(strip_r, terra::buffer(geom, match_m)))
  data.table::setnames(e, c('ID', 'year'))
  e <- e[!is.na(year) & year > 0, .N, by = .(ID, year)]
  data.table::setorder(e, ID, -N, year)
  e <- e[, .SD[1], by = ID]
  out <- rep(NA_integer_, nrow(geom))
  out[e$ID] <- as.integer(e$year)
  out
}

#' @title Strips with no line nearby, thinned to centrelines
#' @param strip_r SpatRaster. Strip years (0 = none, 1 = no year).
#' @param ln sf. The lines.
#' @param rb named list. The road builder's settings.
#' @param category character.
#' @return SpatVector of lines (columns as [build_roads()]'s), or NULL.
#' @keywords internal
#' @noRd
strip_centrelines <- function(strip_r, ln, rb, category) {
  if (!requireNamespace('centerline', quietly = TRUE)) {
    stop('road_builder needs the centerline package', call. = FALSE)
  }
  match_m <- as.numeric(rb$match_m %||% 100)
  tile_m <- as.numeric(rb$tile_m %||% 50000)
  min_cells <- as.integer(rb$min_strip_cells %||% 10)
  simplify <- as.numeric(rb$keep %||% 1)
  cell_area <- prod(terra::res(strip_r))
  e <- as.vector(terra::ext(strip_r))
  xs <- seq(e[1], e[2], by = tile_m)
  ys <- seq(e[3], e[4], by = tile_m)
  lv <- terra::vect(ln)
  out <- list()
  for (x0 in xs) {
    for (y0 in ys) {
      core <- terra::ext(x0, min(x0 + tile_m, e[2]), y0, min(y0 + tile_m, e[4]))
      r <- terra::crop(strip_r, core, snap = 'out')
      if (!any(terra::values(r, mat = FALSE) > 0, na.rm = TRUE)) {
        next
      }
      near <- terra::crop(lv, core + match_m)
      if (nrow(near) > 0) {
        b <- terra::rasterize(terra::buffer(near, match_m), r, touches = TRUE)
        r <- terra::mask(r, b, inverse = TRUE)
      }
      r <- terra::classify(r, cbind(0, NA))
      if (all(is.na(terra::values(r, mat = FALSE)))) {
        next
      }
      p <- terra::disagg(terra::as.polygons(r, dissolve = TRUE))
      names(p) <- 'burn'
      p <- p[terra::expanse(p, unit = 'm') >= min_cells * cell_area]
      if (nrow(p) == 0) {
        next
      }
      # one skeleton per polygon, keeping its columns
      s <- terra::vect(centerline::cnt_skeleton(sf::st_as_sf(p), keep = simplify))
      if (nrow(s) == 0) {
        next
      }
      s$category <- category
      s$subtype <- 'strip_only'
      s$year <- as.integer(ifelse(s$burn %in% 1L, NA, s$burn))
      s$file <- 'road_builder'
      s$how <- 'strip_only'
      out[[length(out) + 1]] <- s[, c('category', 'subtype', 'year', 'file', 'how')]
    }
  }
  if (length(out)) do.call(rbind, out) else NULL
}

#' @title Length of the built roads by how they were made
#' @param x sf. The built roads.
#' @return data.table: how, km, no_year (km), first_year, last_year.
#' @keywords internal
#' @noRd
road_summary <- function(x) {
  d <- data.table::data.table(
    how = x$how,
    year = x$year,
    km = as.numeric(sf::st_length(x)) / 1000
  )
  d[,
    .(
      km = sum(km),
      no_year_km = sum(km[is.na(year)]),
      first_year = if (all(is.na(year))) NA_integer_ else min(year, na.rm = TRUE),
      last_year = if (all(is.na(year))) NA_integer_ else max(year, na.rm = TRUE)
    ),
    by = how
  ][order(how)]
}
