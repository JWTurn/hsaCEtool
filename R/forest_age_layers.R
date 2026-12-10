# === Forest age layers --------------------------------------------------------------
# Yearly forest age from maps made every few years (SCANFI v2, 1985-2025 every
# 5 years) or once (NTEMS, 2019). Replaces the forest age section of NMC_CEtool
# scripts/3-prep-land-UPDATED.R, which shifted the 2019 NTEMS map by the years
# from 2019 and so missed stands burned or harvested since.

#' @title Put one forest age map onto the finest template
#' @param sourceFile character. The map, web address or local file.
#' @param templates character. Template files from [make_templates()], finest first.
#' @param out character. File to write.
#' @param archiveFile character. For a zipped map (NTEMS), the file inside the
#'   zip; NULL otherwise.
#' @param zero_is_na logical. TRUE where 0 means not forest (NTEMS).
#' @inheritParams raster_source
#' @return `out`.
#' @author Julie W. Turner
#' @export
prep_forest_age_map <- function(
  sourceFile,
  templates,
  out,
  archiveFile = NULL,
  zero_is_na = FALSE,
  access = 'stream',
  cache = 'inputs'
) {
  reproducible::checkPath(dirname(out), create = TRUE)
  warped <- warp_resample(
    in_archive(raster_source(sourceFile, access, cache), archiveFile),
    templates[1],
    method = 'near'
  )
  on.exit(unlink(warped), add = TRUE)
  r <- terra::rast(warped)
  if (isTRUE(zero_is_na)) {
    r <- terra::subst(r, 0, NA)
  }
  ## named after the output, not the temporary file, so the same map gives the same file
  names(r) <- tools::file_path_sans_ext(basename(out))
  terra::writeRaster(
    terra::mask(r, terra::rast(templates[1])),
    out,
    datatype = 'INT2S',
    gdal = c('COMPRESS=DEFLATE', 'TILED=YES', 'BIGTIFF=IF_SAFER'),
    overwrite = TRUE
  )
  out
}

#' @title Build one year's forest age layers
#' @description Uses the latest map at or before `year` (or, for earlier
#'   years, the first map), adding the years since the map (or taking away
#'   the years before it; ages below 0 become NA, the stand not yet there).
#'   With `resets`, a forested 30 m cell burned or harvested after the map
#'   year, up to `year`, gets the years since its most recent disturbance;
#'   going back before the map, a cell disturbed between `year` and the map
#'   year gets NA (its age then is unknown). Cells that are not forest in the
#'   map stay NA. Each coarser cell gets the mean age of its forested 30 m
#'   cells. Counting is done at the finest resolution asked for, one band of
#'   rows at a time, and coarser ones are built from those sums, so they are exact.
#' @param maps character. Forest age maps on the finest template ([prep_forest_age_map()]).
#' @param map_years integer. The year of each map.
#' @param year integer. Year to build.
#' @param resets data.table or NULL. Columns `cell` (in `margin`) and `year`:
#'   fire and harvest history (see [canlad_annual_harvest()], [fire_cells()]).
#' @param resolutions numeric. Cell sizes (m) to build; each needs a template.
#' @param templates character. Template files from [make_templates()], finest first.
#' @param out_dir character. Folder to write to.
#' @param margin character. The template with a margin, which `resets`' cell
#'   numbers refer to (NULL if they refer to the finest template).
#' @return character. Files written, named `forest_age_<res>m_<year>.tif`.
#' @author Julie W. Turner
#' @export
build_forest_age_year <- function(
  maps,
  map_years,
  year,
  resets = NULL,
  resolutions,
  templates,
  out_dir,
  margin = NULL
) {
  reproducible::checkPath(out_dir, create = TRUE)
  yr <- year # (data.table columns are also called year and row)
  m <- if (any(map_years <= year)) max(map_years[map_years <= year]) else min(map_years)
  age <- terra::rast(maps[match(m, map_years)])
  fine <- terra::rast(templates[1])
  resolutions <- sort(unique(resolutions))
  res1 <- resolutions[1]
  coarse <- terra::rast(template_file(templates, res1))
  f <- round(res1 / terra::res(fine)[1])
  nc <- terra::ncol(fine)
  ncc <- terra::ncol(coarse)
  cc <- (seq_len(nc) - 1) %/% f + 1

  # disturbances that change the age, as rows and columns of the finest template
  rs <- NULL
  if (!is.null(resets) && nrow(resets)) {
    rs <- to_fine_cells(resets, fine, margin)
    rs <- if (year >= m) {
      rs[year > m & year <= yr, .(year = max(year)), by = .(row, col)]
    } else {
      unique(rs[year > yr & year <= m, .(row, col)])
    }
  }

  out <- terra::rast(coarse, nlyrs = 2)
  terra::readStart(age)
  on.exit(terra::readStop(age), add = TRUE)
  tmp <- tempfile(fileext = '.tif')
  terra::writeStart(out, tmp, overwrite = TRUE, datatype = 'FLT4S')
  for (i in seq_len(terra::nrow(coarse))) {
    r0 <- (i - 1) * f + 1
    nr <- min(f, terra::nrow(fine) - r0 + 1)
    v <- terra::readValues(age, r0, nr, 1, nc) + (year - m)
    if (year < m) {
      v[!is.na(v) & v < 0] <- NA
    }
    if (!is.null(rs)) {
      b <- rs[row >= r0 - 1 & row < r0 - 1 + nr]
      if (nrow(b)) {
        k <- (b$row - (r0 - 1)) * nc + b$col + 1
        if (year >= m) {
          forest <- !is.na(v[k])
          v[k[forest]] <- year - b$year[forest]
        } else {
          v[k] <- NA
        }
      }
    }
    ok <- !is.na(v)
    col <- rep(cc, nr)[ok]
    n <- tabulate(col, nbins = ncc)
    s <- numeric(ncc)
    sums <- rowsum(v[ok], col)
    s[as.integer(rownames(sums))] <- sums[, 1]
    terra::writeValues(out, cbind(ifelse(n > 0, s / n, NA), ifelse(n > 0, n, NA)), i, 1)
  }
  terra::writeStop(out)
  out <- terra::rast(tmp)

  gdal_opts <- c('COMPRESS=DEFLATE', 'TILED=YES')
  files <- character()
  for (res in resolutions) {
    p <- if (res == res1) out else coarser_props(out, round(res / res1))
    r <- terra::mask(p[[1]], terra::rast(template_file(templates, res)))
    names(r) <- 'forest_age'
    file <- file.path(out_dir, sprintf('forest_age_%sm_%d.tif', res, year))
    terra::writeRaster(r, file, datatype = 'FLT4S', gdal = gdal_opts, overwrite = TRUE)
    files <- c(files, file)
  }
  files
}

#' @title Row and column in the finest template of cells numbered in another grid
#' @param history data.table with `cell` and `year`.
#' @param fine SpatRaster. Finest template.
#' @param margin character or NULL. The grid `cell` refers to (NULL = `fine`).
#' @return data.table with `row`, `col` (from 0) and `year`, inside `fine` only.
#' @keywords internal
#' @noRd
to_fine_cells <- function(history, fine, margin = NULL) {
  grid <- if (is.null(margin)) fine else terra::rast(margin)
  base <- terra::res(fine)[1]
  off_row <- round((terra::ymax(grid) - terra::ymax(fine)) / base)
  off_col <- round((terra::xmin(fine) - terra::xmin(grid)) / base)
  h <- data.table::as.data.table(history)[, .(
    row = (cell - 1) %/% terra::ncol(grid) - off_row,
    col = (cell - 1) %% terra::ncol(grid) - off_col,
    year
  )]
  h[row >= 0 & row < terra::nrow(fine) & col >= 0 & col < terra::ncol(fine)]
}

#' @title Which forest age maps are needed for some years
#' @param map_years integer. Years with a map.
#' @param first_year,last_year integer. Years to build.
#' @return integer. The maps used: the latest at or before each year (or the
#'   first map, for years before it).
#' @author Julie W. Turner
#' @export
age_maps_used <- function(map_years, first_year, last_year) {
  map_years <- sort(unique(as.integer(map_years)))
  used <- purrr::map_int(first_year:last_year, function(y) {
    if (any(map_years <= y)) max(map_years[map_years <= y]) else min(map_years)
  })
  sort(unique(used))
}

#' @title Stand origin and photo year of each VRI polygon
#' @param tab data.frame. A release's polygon table (from [vri_release_grid()]).
#' @return list: `FEATURE_ID`, `origin` (year of `PROJECTED_DATE` minus `PROJ_AGE_1`) and
#'   `ref_year` (`REFERENCE_YEAR`, the year the stand was described).
#' @keywords internal
#' @noRd
vri_polygon_ages <- function(tab) {
  proj <- as.integer(format(as.Date(tab$PROJECTED_DATE), '%Y'))
  list(
    FEATURE_ID = tab$FEATURE_ID,
    origin = proj - as.integer(tab$PROJ_AGE_1),
    ref_year = as.integer(tab$REFERENCE_YEAR)
  )
}

#' @title Build one year's forest age layers from VRI releases
#' @description Stand age in `year` (`landscape: forest_age: source: vri`), at 30 m, from:
#'   \itemize{
#'     \item each cell's last harvest or fire (`events`, salvage harvests folded into the
#'       fire, as for species): age = years since it; except after the event types in
#'       `regrowth: photo_keep_types`, where VRI photographed the stand after the event and
#'       dates its origin more than `photo_age_margin` years before it (an uncut patch):
#'       VRI's age is kept;
#'     \item otherwise the stand origin of the VRI release picked as for species (the newest
#'       made before the cell's next harvest or fire): `year` minus (projected year minus
#'       projected age);
#'     \item where that release has no age, or dates the stand after `year` (replaced since
#'       by something not recorded), the origin from `fallback_maps` (e.g. SCANFI: the
#'       latest map at or before `year`, else the first; map year minus its age), if not
#'       after `year`; else missing.
#'   }
#'   The rules are applied by `forestInputs::standAgeFromEvents()`. Each coarser cell gets
#'   the mean age of its 30 m cells with an age, counted at the finest resolution asked for,
#'   one band of rows at a time (coarser ones from those sums, so exact). Also writes
#'   `forest_age_summary_<year>.csv`: how many 30 m cells took their age from each source.
#' @inheritParams build_species_year
#' @param fallback_maps character or NULL. Forest age maps on the finest template
#'   ([prep_forest_age_map()]), used where VRI has no age.
#' @param fallback_years integer or NULL. The year of each map.
#' @param regrowth named list. `landscape: regrowth:`; uses `photo_age_margin` (default 5)
#'   and `photo_keep_types` (see [photo_keep_types()]).
#' @return character. Files written: `forest_age_<res>m_<year>.tif` and the summary.
#' @author Julie W. Turner
#' @export
build_forest_age_vri_year <- function(
  grids,
  asof,
  year,
  events,
  fallback_maps = NULL,
  fallback_years = NULL,
  regrowth = list(),
  resolutions,
  templates,
  out_dir,
  margin = NULL
) {
  stopifnot(length(year) == 1, length(grids) == length(asof), length(grids) > 0)
  if (is.unsorted(asof, strictly = TRUE)) {
    stop('build_forest_age_vri_year(): releases must be in increasing order of asof', call. = FALSE)
  }
  # looked up here, so the package checks without a forestInputs that has it (Suggests)
  if (
    !requireNamespace('forestInputs', quietly = TRUE) ||
      !exists('standAgeFromEvents', asNamespace('forestInputs'), inherits = FALSE)
  ) {
    stop(
      'Stand age from VRI needs the forestInputs package with standAgeFromEvents() ',
      '(landscape: forest_age: source: vri).',
      call. = FALSE
    )
  }
  stand_age <- getExportedValue('forestInputs', 'standAgeFromEvents')
  reproducible::checkPath(out_dir, create = TRUE)
  yr <- as.integer(year)
  age_margin <- regrowth$photo_age_margin %||% 5
  keep_types <- photo_keep_types(regrowth)
  polys <- purrr::map(grids, function(g) {
    vri_polygon_ages(nanoparquet::read_parquet(g[2]))
  })

  fine <- terra::rast(templates[1])
  nc <- terra::ncol(fine)
  ids <- purrr::map(grids, function(g) {
    terra::crop(terra::rast(g[1]), fine, snap = 'near', filename = tempfile(fileext = '.tif'))
  })
  on.exit(unlink(purrr::map_chr(ids, terra::sources)), add = TRUE)
  fb <- NULL
  if (length(fallback_maps)) {
    fallback_years <- as.integer(fallback_years)
    fb_year <- if (any(fallback_years <= yr)) {
      max(fallback_years[fallback_years <= yr])
    } else {
      min(fallback_years)
    }
    fb <- terra::rast(fallback_maps[match(fb_year, fallback_years)])
  }

  # each cell's next and last event, by index in the finest template
  nxt <- data.table::data.table(k = integer(), next_year = integer())
  lst <- data.table::data.table(k = integer(), last_year = integer(), type = character())
  if (!is.null(events) && nrow(events)) {
    nx <- next_event(events, yr)
    nxt <- nx[, .(k = fine_index(cell, fine, margin), next_year = year)][!is.na(k)]
    ls <- last_event(events, yr)
    lst <- ls[, .(k = fine_index(cell, fine, margin), last_year = year, type = as.character(type))][
      !is.na(k)
    ]
  }
  data.table::setkey(nxt, k)
  data.table::setkey(lst, k)

  resolutions <- sort(unique(resolutions))
  res1 <- resolutions[1]
  coarse <- terra::rast(template_file(templates, res1))
  f <- round(res1 / terra::res(fine)[1])
  ncc <- terra::ncol(coarse)
  cc <- (seq_len(nc) - 1) %/% f + 1
  R <- length(asof)
  sources <- c('disturbance', 'inventoryAfterDisturbance', 'inventory', 'fallback')
  tally <- stats::setNames(numeric(length(sources) + 2), c('cells', sources, 'unknown'))

  out <- terra::rast(coarse, nlyrs = 2)
  tmp <- tempfile(fileext = '.tif')
  on.exit(unlink(tmp), add = TRUE)
  terra::writeStart(out, tmp, overwrite = TRUE, datatype = 'FLT4S')
  terra::readStart(fine)
  purrr::walk(ids, terra::readStart)
  if (!is.null(fb)) {
    terra::readStart(fb)
  }
  on.exit(
    {
      terra::readStop(fine)
      purrr::walk(ids, terra::readStop)
      if (!is.null(fb)) terra::readStop(fb)
    },
    add = TRUE,
    after = FALSE
  )

  for (i in seq_len(terra::nrow(coarse))) {
    r0 <- (i - 1) * f + 1
    nr <- min(f, terra::nrow(fine) - r0 + 1)
    n <- nr * nc
    off <- (r0 - 1) * nc
    inside <- !is.na(terra::readValues(fine, r0, nr, 1, nc))
    band <- function(tab) tab[k > off & k <= off + n]

    nyear <- rep(Inf, n)
    b <- band(nxt)
    nyear[b$k - off] <- b$next_year
    pick <- findInterval(nyear - 1, asof) # newest release with asof < next event, as species
    origin <- ref <- rep(NA_integer_, n)
    for (r in seq_len(R)) {
      sel <- which(inside & pick == r)
      if (!length(sel)) {
        next
      }
      hit <- match(terra::readValues(ids[[r]], r0, nr, 1, nc)[sel], polys[[r]]$FEATURE_ID)
      origin[sel] <- polys[[r]]$origin[hit]
      ref[sel] <- polys[[r]]$ref_year[hit]
    }
    last <- rep(NA_integer_, n)
    type <- rep(NA_character_, n)
    b <- band(lst)
    last[b$k - off] <- b$last_year
    type[b$k - off] <- b$type
    fb_origin <- if (is.null(fb)) {
      NULL
    } else {
      map_origin(terra::readValues(fb, r0, nr, 1, nc), fb_year)
    }

    a <- stand_age(
      yr,
      lastYear = last,
      lastType = type,
      origin = origin,
      photoYear = ref,
      fallbackOrigin = fb_origin,
      keepOlderTypes = keep_types,
      olderBy = age_margin
    )
    v <- as.numeric(a$age)
    v[!inside] <- NA
    src <- a$source[inside]
    tally['cells'] <- tally['cells'] + sum(inside)
    for (s in sources) {
      tally[s] <- tally[s] + sum(src == s, na.rm = TRUE)
    }
    tally['unknown'] <- tally['unknown'] + sum(is.na(src))

    ok <- !is.na(v)
    col <- rep(cc, nr)[ok]
    cnt <- tabulate(col, nbins = ncc)
    s <- numeric(ncc)
    if (any(ok)) {
      sums <- rowsum(v[ok], col)
      s[as.integer(rownames(sums))] <- sums[, 1]
    }
    terra::writeValues(out, cbind(ifelse(cnt > 0, s / cnt, NA), ifelse(cnt > 0, cnt, NA)), i, 1)
  }
  terra::writeStop(out)
  out <- terra::rast(tmp)

  gdal_opts <- c('COMPRESS=DEFLATE', 'TILED=YES')
  files <- character()
  for (res in resolutions) {
    p <- if (res == res1) out else coarser_props(out, round(res / res1))
    r <- terra::mask(p[[1]], terra::rast(template_file(templates, res)))
    names(r) <- 'forest_age'
    file <- file.path(out_dir, sprintf('forest_age_%sm_%d.tif', res, yr))
    terra::writeRaster(r, file, datatype = 'FLT4S', gdal = gdal_opts, overwrite = TRUE)
    files <- c(files, file)
  }
  sfile <- file.path(out_dir, sprintf('forest_age_summary_%d.csv', yr))
  data.table::fwrite(data.table::data.table(year = yr, t(tally)), sfile)
  c(files, sfile)
}

#' @title Origin year from an age map
#' @param age numeric. Ages in the map's year.
#' @param map_year integer. The map's year.
#' @return integer. `map_year - age` (NA where the age is).
#' @keywords internal
#' @noRd
map_origin <- function(age, map_year) {
  as.integer(map_year - round(age))
}
