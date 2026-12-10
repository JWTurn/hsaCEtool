# === Fire severity layers --------------------------------------------------------
# Burn severity of each cell's most recent fire, from CanLaBS (Canada Landsat
# Burned Severity v2, Natural Resources Canada): dNBR, the drop in a burn index
# between Landsat images before and a year after the fire, times 1000 (higher is
# more severe), for every 30 m cell inside NBAC fire outlines, 1985 on. CanLaBS
# keeps one value per cell, for that cell's most recent NBAC fire, with that
# fire's year in a second raster. So a cell's dNBR is used only when that year is
# the year of the cell's most recent fire up to the year built; a cell that burned
# again later (after the year built, but before CanLaBS was made) has no known
# severity for the earlier fire.

#' @title CanLaBS map on the finest template
#' @description Puts one CanLaBS raster (dNBR, or the year of the fire it
#'   describes) onto the finest template (nearest cell, cut to the study area).
#' @param sourceFile character. Raster file or web address.
#' @param templates character. Template files from [make_templates()], finest first.
#' @param out character. File to write.
#' @param access character. "stream" (read over the web) or "download"
#'   (see [raster_source()]).
#' @param cache character. Folder for downloads.
#' @return `out`.
#' @author Julie W. Turner
#' @export
prep_fire_severity_map <- function(
  sourceFile,
  templates,
  out,
  access = 'stream',
  cache = 'inputs'
) {
  reproducible::checkPath(dirname(out), create = TRUE)
  warped <- warp_resample(raster_source(sourceFile, access, cache), templates[1], method = 'near')
  on.exit(unlink(warped), add = TRUE)
  r <- terra::rast(warped)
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

#' @title Build one year's fire severity layers
#' @description For each 30 m cell, its most recent fire up to `year` (within
#'   `recent_years`), and that fire's dNBR from CanLaBS when the CanLaBS fire
#'   year matches (otherwise the severity is unknown). Then, for each resolution:
#'   - `dnbr`: mean dNBR of the burned cells with a known severity (NA where
#'     there are none);
#'   - `high`: share of the cell's 30 m cells burned at `high` dNBR or more;
#'   - `moderate`: share burned at `moderate` dNBR or more but below `high`;
#'   - `unknown`: share burned in or after `first_year` with unknown severity
#'     (no CanLaBS value, or CanLaBS describes a later fire of the cell);
#'   - `before`: share whose fire was before `first_year`, the first year
#'     CanLaBS covers (no severity data).
#'   `high` and `moderate` count cells of unknown severity, or burned before
#'   `first_year`, as neither.
#' @param history data.table. Columns `cell` (in `margin`) and `year`: fire
#'   history (see [fire_cells()]).
#' @param dnbr_map character. dNBR on the finest template ([prep_fire_severity_map()]).
#' @param year_map character. CanLaBS fire year on the finest template.
#' @param metrics character. Any of "dnbr", "high", "moderate", "unknown", "before".
#' @param resolutions numeric. Cell sizes (m) to build; each needs a template.
#' @param year integer. Year to build.
#' @param recent_years numeric. Count fires in the past this many years (Inf: any).
#' @param templates character. Template files from [make_templates()], finest first.
#' @param out_dir character. Folder to write to.
#' @param prefix character. File name prefix.
#' @param high numeric. dNBR from which a cell counts as burned at high severity.
#' @param moderate numeric. dNBR from which a cell counts as burned at moderate severity.
#' @param margin character. The template with a margin, which `history`'s cell
#'   numbers refer to (NULL if they refer to the finest template).
#' @param first_year integer. First fire year CanLaBS covers; earlier fires have
#'   no severity data.
#' @return character. Files written, named `<prefix>_<metric>_<res>m_<year>.tif`.
#' @author Julie W. Turner
#' @export
build_fire_severity_year <- function(
  history,
  dnbr_map,
  year_map,
  metrics,
  resolutions,
  year,
  recent_years,
  templates,
  out_dir,
  prefix = 'fire_severity',
  high = 568,
  moderate = 311,
  margin = NULL,
  first_year = 1985
) {
  metrics <- match.arg(
    metrics,
    c('dnbr', 'high', 'moderate', 'unknown', 'before'),
    several.ok = TRUE
  )
  reproducible::checkPath(out_dir, create = TRUE)
  yr <- as.integer(year)
  fine <- terra::rast(templates[1])
  base <- terra::res(fine)[1]
  grid <- if (is.null(margin)) fine else terra::rast(margin)
  off_row <- round((terra::ymax(grid) - terra::ymax(fine)) / base)
  off_col <- round((terra::xmin(fine) - terra::xmin(grid)) / base)
  h <- data.table::as.data.table(history)[, .(cell, year)]
  # each cell's most recent fire up to the year, if recent enough
  h <- h[year <= yr, .(year = max(year)), by = cell][year > yr - recent_years]
  h[, `:=`(
    row = (cell - 1) %/% terra::ncol(grid) - off_row,
    col = (cell - 1) %% terra::ncol(grid) - off_col
  )]
  h <- h[row >= 0 & row < terra::nrow(fine) & col >= 0 & col < terra::ncol(fine)]
  h[, fcell := row * terra::ncol(fine) + col + 1]
  h[, `:=`(dnbr = NA_real_, map_year = NA_integer_)]
  if (nrow(h)) {
    h <- h[!is.na(terra::extract(fine, fcell)[[1]])]
  }
  if (nrow(h)) {
    h[, dnbr := as.numeric(terra::extract(terra::rast(dnbr_map), fcell)[[1]])]
    h[, map_year := as.integer(terra::extract(terra::rast(year_map), fcell)[[1]])]
    # the dNBR is for CanLaBS's fire: unknown when that is not this cell's fire
    h[is.na(map_year) | map_year != year | year < first_year, dnbr := NA_real_]
  }
  gdal_opts <- c('COMPRESS=DEFLATE', 'TILED=YES')
  files <- character()
  for (res in sort(unique(resolutions))) {
    tr <- terra::rast(template_file(templates, res))
    f <- res / base
    n <- terra::values(tr, mat = FALSE)
    h[, cid := (row %/% f) * terra::ncol(tr) + col %/% f + 1]
    for (m in metrics) {
      v <- if (m == 'dnbr') rep(NA_real_, length(n)) else ifelse(is.na(n), NA_real_, 0)
      if (m == 'dnbr') {
        a <- h[!is.na(dnbr), .(v = mean(dnbr)), by = cid]
        v[a$cid] <- a$v
      } else if (m %in% c('unknown', 'before')) {
        a <- if (m == 'unknown') {
          h[is.na(dnbr) & year >= first_year, .(k = .N), by = cid]
        } else {
          h[year < first_year, .(k = .N), by = cid]
        }
        v[a$cid] <- a$k / n[a$cid]
      } else {
        lo <- if (m == 'high') high else moderate
        hi <- if (m == 'high') Inf else high
        a <- h[!is.na(dnbr) & dnbr >= lo & dnbr < hi, .(k = .N), by = cid]
        v[a$cid] <- a$k / n[a$cid]
      }
      r <- terra::rast(tr)
      terra::values(r) <- v
      names(r) <- paste0(prefix, '_', m)
      out <- file.path(out_dir, sprintf('%s_%s_%sm_%d.tif', prefix, m, res, yr))
      terra::writeRaster(r, out, datatype = 'FLT4S', gdal = gdal_opts, overwrite = TRUE)
      files <- c(files, out)
    }
  }
  files
}
