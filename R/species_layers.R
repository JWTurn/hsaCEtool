# === Tree species layers from VRI releases ---------------------------------------------------
# Yearly share of each model species in each cell, from the BC VRI releases put on the grid
# (see vri_release_grid()), the cells' harvests and fires (see disturbance_events()) and the
# regrowth settings (landscape: regrowth:). For each year and 30 m cell:
#   - the stand is read from the newest release made before the cell's next harvest or fire
#     (its "as of" year before the event's year), so a later event does not show too early;
#   - a cell whose last event is more recent than the years its type takes to regrow is
#     "regenerating" and has no species (0), unless VRI photographed it after the event with an
#     age older than the event (an unburned or uncut patch), which is standing forest (only
#     after the event types in `photo_keep_types`, default both);
#   - otherwise each model species' share of the stand, from the release's species percents
#     through the species crosswalk; non-treed polygons are 0 for every species.
# Cells with no VRI polygon (outside BC, gaps) are missing; SCANFI fills them later.
# Two values per species: `share` (percent of the stand / 100) and `crown` (share x crown
# closure / 100, closer to SCANFI's crown cover).
# Optional harvest classes: the share of all cells that were harvested (not an uncut patch VRI
# photographed later) and are still regenerating (`regen`) or have regrown (`regrown`), going
# by the cell's last harvest, whatever came after it (a cut burned since still counts); or, with
# `regen_last` and `regrown_last`, only cells whose last event of any kind is that harvest (the
# rule the species layers use). Optionally also the mean years since harvest of the cells in a
# class (`harvest_ages`).

#' @title Years a stand takes to count as forest again, by type of event
#' @description From `landscape: regrowth:`: the row of `years_to_cover` for
#'   `regen_cover_pct`. Stops if that cover has no row, or the row lacks harvest or fire.
#' @param regrowth named list. `landscape: regrowth:`, with `regen_cover_pct` (percent tree
#'   cover) and `years_to_cover` (by cover, years by event type, e.g.
#'   `list('25' = list(harvest = 20, fire = 25))`).
#' @return named integer: `fire`, `harvest`.
#' @author Julie W. Turner
#' @export
regrowth_years <- function(regrowth) {
  cover <- regrowth$regen_cover_pct
  if (length(cover) != 1 || is.na(suppressWarnings(as.numeric(cover)))) {
    stop(
      'landscape: regrowth: regen_cover_pct must be one number (percent tree cover)',
      call. = FALSE
    )
  }
  row <- regrowth$years_to_cover[[as.character(cover)]]
  if (is.null(row)) {
    stop(
      'landscape: regrowth: years_to_cover has no entry for regen_cover_pct ',
      cover,
      ' (has: ',
      paste(names(regrowth$years_to_cover), collapse = ', '),
      ')',
      call. = FALSE
    )
  }
  types <- c('fire', 'harvest')
  yrs <- suppressWarnings(as.integer(unlist(row[types])))
  if (length(yrs) != 2 || anyNA(yrs) || any(yrs < 0)) {
    stop(
      'landscape: regrowth: years_to_cover: ',
      cover,
      ' needs harvest and fire, each a number of years (0 or more)',
      call. = FALSE
    )
  }
  stats::setNames(yrs, types)
}

#' @title Event types after which an older stand photographed later is kept
#' @description From `landscape: regrowth: photo_keep_types`: after these types of event, a
#'   stand VRI photographed after the event and dates more than `photo_age_margin` years
#'   before it is taken to have survived it (standing forest, with VRI's species and age).
#'   Unset: both "fire" and "harvest".
#' @param regrowth named list. `landscape: regrowth:`.
#' @return character. Some of "fire", "harvest" (none: never kept).
#' @author Julie W. Turner
#' @export
photo_keep_types <- function(regrowth) {
  types <- regrowth$photo_keep_types
  if (is.null(types)) {
    return(c('fire', 'harvest'))
  }
  types <- as.character(unlist(types))
  bad <- setdiff(types, c('fire', 'harvest'))
  if (length(bad)) {
    stop(
      'landscape: regrowth: photo_keep_types may only hold fire and harvest; got ',
      paste(bad, collapse = ', '),
      call. = FALSE
    )
  }
  types
}

#' @title Read the species crosswalk for VRI
#' @description Reads a CSV matching BC species codes (as in VRI's `SPECIES_CD_*`) to model
#'   species. Columns: `code` and `model_species`; optional `source` (only rows with "VRI"
#'   kept) and `bec_zone` (where the row applies, separated by `;`: BEC zones, e.g. `ICH`, or
#'   zones with subzone, e.g. `ESSFwc`; blank: everywhere), so one code can go to different
#'   model species by zone or subzone (e.g. "H" to western or mountain hemlock). A blank
#'   `model_species` means the code is known but not modelled. Optional `type`: "Deciduous"
#'   marks broadleaf codes (for the broadleaf share of regrown cuts); blank: not known.
#' @param file character. The CSV.
#' @return data.table with `code` (upper case), `model_species`, `bec_zone` and `type`.
#' @author Julie W. Turner
#' @export
read_species_crosswalk <- function(file) {
  xw <- data.table::fread(file, colClasses = 'character', na.strings = c('', 'NA'))
  lacking <- setdiff(c('code', 'model_species'), names(xw))
  if (length(lacking)) {
    stop(
      'The species crosswalk lacks the columns: ',
      paste(lacking, collapse = ', '),
      call. = FALSE
    )
  }
  if ('source' %in% names(xw)) {
    xw <- xw[source == 'VRI']
  }
  if (!'bec_zone' %in% names(xw)) {
    xw[, bec_zone := NA_character_]
  }
  if (!'type' %in% names(xw)) {
    xw[, type := NA_character_]
  }
  blank <- function(x) {
    x <- trimws(x)
    x[!is.na(x) & !nzchar(x)] <- NA_character_
    x
  }
  xw <- xw[, .(
    code = toupper(trimws(code)),
    model_species = blank(model_species),
    bec_zone = blank(bec_zone),
    type = blank(type)
  )]
  xw[]
}

#' @title Model species values of each polygon of one VRI release
#' @description Matches each polygon's species codes to model species through the
#'   crosswalk (by code, and BEC zone or zone with subzone where the crosswalk gives one) and
#'   sums the percents of codes going to the same model species. Stops, naming them, on codes
#'   the crosswalk lacks and on codes it matches to no row, or more than one row, for a
#'   polygon's BEC zone and subzone.
#' @param tab data.frame. Polygon table from [vri_release_grid()].
#' @param crosswalk data.table from [read_species_crosswalk()].
#' @param species character. Model species to keep.
#' @return list: `FEATURE_ID`; `values`, a matrix with one column per species for the share
#'   then one per species for the crown cover (0-1; 0 in non-treed polygons; crown missing
#'   where a treed polygon has no crown closure); `stand`, a matrix with columns `treed` (the
#'   share of the stand in any species, modelled or not: 1 in most treed polygons),
#'   `broadleaf` (in codes of crosswalk type "Deciduous") and `untyped` (in codes with no
#'   type), 0 in non-treed polygons; `ref_year` (photo year) and `origin` (the year the stand
#'   started: projection year minus age).
#' @keywords internal
#' @noRd
vri_polygon_values <- function(tab, crosswalk, species) {
  tab <- data.table::as.data.table(tab)
  zone <- toupper(trimws(as.character(tab$BEC_ZONE_CODE)))
  sub <- toupper(trimws(as.character(tab$BEC_SUBZONE)))
  zone_sub <- ifelse(is.na(sub) | !nzchar(sub), NA_character_, paste0(zone, sub))
  long <- data.table::rbindlist(purrr::map(1:6, function(j) {
    data.table::data.table(
      row = seq_len(nrow(tab)),
      slot = j,
      code = toupper(trimws(as.character(tab[[paste0('SPECIES_CD_', j)]]))),
      pct = as.numeric(tab[[paste0('SPECIES_PCT_', j)]]),
      zone = zone,
      zone_sub = zone_sub
    )
  }))
  long <- long[!is.na(code) & nzchar(code) & !is.na(pct) & pct > 0]
  unknown <- setdiff(unique(long$code), crosswalk$code)
  if (length(unknown)) {
    stop(
      'The species crosswalk lacks these VRI codes: ',
      paste(sort(unknown), collapse = ', '),
      call. = FALSE
    )
  }
  m <- crosswalk[long, on = 'code', allow.cartesian = TRUE]
  applies <- is.na(m$bec_zone) |
    purrr::pmap_lgl(list(m$bec_zone, m$zone, m$zone_sub), function(z, pz, pzs) {
      any(c(pz, pzs) %in% toupper(trimws(strsplit(z, ';', fixed = TRUE)[[1]])), na.rm = TRUE)
    })
  m <- m[applies]
  m[, where := data.table::fifelse(is.na(zone_sub), zone, zone_sub)]
  n <- m[, .N, by = .(row, slot, code, where)]
  if (any(n$N > 1)) {
    bad <- unique(n[N > 1, paste0(code, ' (', where, ')')])
    stop(
      'The species crosswalk matches more than one row for: ',
      paste(bad, collapse = ', '),
      call. = FALSE
    )
  }
  none <- long[!m, on = .(row, slot)]
  if (nrow(none)) {
    bad <- unique(none[, paste0(
      code,
      ' (',
      data.table::fifelse(is.na(zone_sub), zone, zone_sub),
      ')'
    )])
    stop(
      'The species crosswalk has no row for these VRI codes in these BEC zones or subzones: ',
      paste(bad, collapse = ', '),
      call. = FALSE
    )
  }
  # the whole stand, every code: its treed, broadleaf and untyped shares
  stand <- matrix(
    0,
    nrow(tab),
    3,
    dimnames = list(NULL, c('treed', 'broadleaf', 'untyped'))
  )
  st <- m[,
    .(
      treed = sum(pct),
      broadleaf = sum(pct[type %in% 'Deciduous']),
      untyped = sum(pct[is.na(type)])
    ),
    by = row
  ]
  stand[st$row, ] <- pmin(as.matrix(st[, .(treed, broadleaf, untyped)]) / 100, 1)
  m <- m[model_species %in% species, .(share = sum(pct) / 100), by = .(row, model_species)]
  share <- matrix(0, nrow(tab), length(species), dimnames = list(NULL, species))
  share[cbind(m$row, match(m$model_species, species))] <- m$share
  treed <- tab$BCLCS_LEVEL_1 %in% 'V' & tab$BCLCS_LEVEL_2 %in% 'T'
  share[!treed, ] <- 0
  cc <- as.numeric(tab$CROWN_CLOSURE)
  crown <- share * cc / 100
  crown[!treed, ] <- 0
  stand[!treed, ] <- 0
  proj <- as.integer(format(as.Date(tab$PROJECTED_DATE), '%Y'))
  list(
    FEATURE_ID = tab$FEATURE_ID,
    values = cbind(share, crown),
    stand = stand,
    ref_year = as.integer(tab$REFERENCE_YEAR),
    origin = proj - as.integer(tab$PROJ_AGE_1)
  )
}

#' @title Build one year's tree species layers from VRI releases
#' @description For every model species, writes the share and the crown cover of the
#'   species in each cell (see the top of this file for the rules), as
#'   \describe{
#'     \item{species_<value>_cell_<species>}{the mean over each cell's 30 m cells with a
#'       VRI polygon, at every resolution in `resolutions`}
#'     \item{species_<value>_<species>}{at resolutions listed in `window_m`, the mean of
#'       those within a circle of that radius (m), as for land cover}
#'   }
#'   with `<value>` "share" or "crown". Non-treed and regenerating cells count as 0, so
#'   harvest lowers the shares. With `harvest_classes`, also writes
#'   `harvest_class_cell_<class>` and `harvest_class_<class>` the same way: the share of all
#'   30 m cells (not only those with VRI) that were harvested, other than an uncut patch (as
#'   above), and are still regenerating (`regen`: fewer years since the last harvest than
#'   harvest's regrowth years) or have regrown (`regrown`). These go by the last harvest,
#'   whatever came after it; `regen_last` and `regrown_last` count only cells whose last event
#'   of any kind is a harvest (a cut burned since is left out), as the species layers do. With
#'   `harvest_ages`, also writes `harvest_class_age_cell_<class>` and
#'   `harvest_class_age_<class>`: the mean years since harvest of that class's cells, over the
#'   same cell or window (missing where the class has no cells). With `stand_values`, also
#'   writes `stand_share_cell_<value>` and `stand_share_<value>` the same way: `treed`, the
#'   share of the cells with VRI that are standing treed forest (every species, modelled or
#'   not; regenerating cells count 0), the total the species shares are part of; and
#'   `broadleaf_regrown`, the mean broadleaf share of the stand (crosswalk type "Deciduous")
#'   in the cells with VRI that have regrown after their last harvest (class `regrown`;
#'   missing where there are none). Also writes
#'   `species_summary_<year>.csv`: how many 30 m cells
#'   took each release, were regenerating (by type) or standing after an event, had no VRI
#'   polygon, and the cells where a release "as of" the very year of the next event would
#'   have been used had that release been allowed (`edge_*`): how many, how many of those
#'   would get other values, and the mean share of the stand that would change; with
#'   `broadleaf_regrown`, also the regrown cells with VRI and the mean share of their stands
#'   in codes with no type (counted neither broadleaf nor not).
#' @param grids list. For each release, its files from [vri_release_grid()] (ID raster and
#'   polygon table), in the order of `asof`.
#' @param asof integer. The year each release shows (see [vri_releases()]), increasing.
#' @param year integer. Year to build.
#' @param events data.table or NULL. From [disturbance_events()]; cells in `margin`.
#' @param crosswalk character. Species crosswalk CSV (see [read_species_crosswalk()]).
#' @param species character. Model species to build.
#' @param regrowth named list. `landscape: regrowth:` (see [regrowth_years()]), with
#'   `photo_age_margin`: years by which a stand photographed after its last event must be
#'   older than the event to count as standing forest (default 5), and
#'   `photo_keep_types`: the event types after which that applies (default both "fire" and
#'   "harvest"; e.g. "harvest" only, where re-photographed burns are not to be trusted).
#' @param resolutions numeric. Cell sizes (m) to build; each needs a template.
#' @param window_m named list. Moving-window radius (m) by resolution.
#' @param templates character. Template files from [make_templates()], finest first.
#' @param out_dir character. Folder to write to.
#' @param margin character or NULL. The template with a margin, which the release grids and
#'   the events' cell numbers refer to (NULL: the finest template).
#' @param harvest_classes character. Harvest classes to build: any of "regen", "regrown",
#'   "regen_last", "regrown_last", or none.
#' @param harvest_ages character. Harvest classes (as above) whose mean years since harvest to
#'   build, or none.
#' @param stand_values character. Any of "treed", "broadleaf_regrown" (see above), or none.
#' @return character. Files written.
#' @author Julie W. Turner
#' @export
build_species_year <- function(
  grids,
  asof,
  year,
  events,
  crosswalk,
  species,
  regrowth,
  resolutions,
  window_m,
  templates,
  out_dir,
  margin = NULL,
  harvest_classes = character(),
  harvest_ages = character(),
  stand_values = character()
) {
  stopifnot(length(year) == 1, length(grids) == length(asof), length(grids) > 0)
  harvest_classes <- sort(unique(harvest_classes))
  harvest_ages <- sort(unique(harvest_ages))
  stand_values <- sort(unique(stand_values))
  bad_sv <- setdiff(stand_values, c('broadleaf_regrown', 'treed'))
  if (length(bad_sv)) {
    stop(
      'build_species_year(): stand_values must be among broadleaf_regrown, treed; got ',
      paste(bad_sv, collapse = ', '),
      call. = FALSE
    )
  }
  bl <- 'broadleaf_regrown' %in% stand_values
  known <- c('regen', 'regrown', 'regen_last', 'regrown_last')
  if (length(setdiff(c(harvest_classes, harvest_ages), known))) {
    stop(
      'build_species_year(): harvest_classes and harvest_ages must be among ',
      paste(known, collapse = ', '),
      call. = FALSE
    )
  }
  # classes needed (for their own layer or for an age), then the layers of the harvest output:
  # each class's share, each age's sum (years x share; divided by the share when written)
  hk <- sort(unique(c(harvest_classes, harvest_ages)))
  h_lyr <- c(hk, if (length(harvest_ages)) paste0('agesum_', harvest_ages))
  H <- length(hk)
  if (is.unsorted(asof, strictly = TRUE)) {
    stop('build_species_year(): releases must be in increasing order of asof', call. = FALSE)
  }
  reproducible::checkPath(out_dir, create = TRUE)
  yr <- as.integer(year)
  regen <- regrowth_years(regrowth)
  age_margin <- regrowth$photo_age_margin %||% 5
  keep_types <- photo_keep_types(regrowth)
  species <- sort(unique(species))
  S <- length(species)
  xw <- read_species_crosswalk(crosswalk)
  lacking <- setdiff(species, xw$model_species)
  if (length(lacking)) {
    stop(
      'The species crosswalk has no codes for the model species: ',
      paste(lacking, collapse = ', '),
      call. = FALSE
    )
  }
  polys <- purrr::map(grids, function(g) {
    vri_polygon_values(nanoparquet::read_parquet(g[2]), xw, species)
  })

  fine <- terra::rast(templates[1])
  nc <- terra::ncol(fine)
  ids <- purrr::map(grids, function(g) {
    terra::crop(terra::rast(g[1]), fine, snap = 'near', filename = tempfile(fileext = '.tif'))
  })
  on.exit(unlink(purrr::map_chr(ids, terra::sources)), add = TRUE)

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
  # each cell's last harvest, whatever came after it (salvage harvests included)
  lsth <- data.table::data.table(k = integer(), last_year = integer())
  if ((any(c('regen', 'regrown') %in% hk) || bl) && !is.null(events) && nrow(events)) {
    lh <- events[type == 'harvest' & year <= yr, .(last_year = max(year)), by = cell]
    lsth <- lh[, .(k = fine_index(cell, fine, margin), last_year = as.integer(last_year))][
      !is.na(k)
    ]
  }
  data.table::setkey(lsth, k)

  resolutions <- sort(unique(resolutions))
  res1 <- resolutions[1]
  coarse <- terra::rast(template_file(templates, res1))
  f <- round(res1 / terra::res(fine)[1])
  ncc <- terra::ncol(coarse)
  cc <- (seq_len(nc) - 1) %/% f + 1
  R <- length(asof)

  outs <- list(
    share = terra::rast(coarse, nlyrs = S + 1),
    crown = terra::rast(coarse, nlyrs = S + 1)
  )
  if (H) {
    outs$harvest <- terra::rast(coarse, nlyrs = length(h_lyr) + 1)
  }
  # standing treed cells over cells with VRI; broadleaf over regrown cells with VRI (sums and
  # counts, divided when written, as the harvest ages)
  s_lyr <- c('treed_sum', 'vri', 'bl_sum', 'regrown_vri')
  if (length(stand_values)) {
    outs$stand <- terra::rast(coarse, nlyrs = length(s_lyr) + 1)
  }
  tmps <- purrr::map_chr(outs, function(o) tempfile(fileext = '.tif'))
  on.exit(unlink(tmps), add = TRUE)
  for (v in names(outs)) {
    terra::writeStart(outs[[v]], tmps[[v]], overwrite = TRUE, datatype = 'FLT4S')
  }
  terra::readStart(fine)
  purrr::walk(ids, terra::readStart)
  on.exit(
    {
      terra::readStop(fine)
      purrr::walk(ids, terra::readStop)
    },
    add = TRUE,
    after = FALSE
  )
  tally <- c(
    cells = 0,
    no_vri = 0,
    regen_fire = 0,
    regen_harvest = 0,
    regrown_harvest = 0,
    standing_after_event = 0,
    no_release = 0,
    stats::setNames(numeric(R), paste0('release_asof_', asof)),
    edge_cells = 0,
    edge_differ = 0,
    edge_change_sum = 0
  )
  any_harvest <- any(c('regen', 'regrown') %in% hk)
  if (any_harvest) {
    # cells by their last harvest, whatever came after it (the regen and regrown classes)
    tally <- c(tally, regen_harvest_any = 0, regrown_harvest_any = 0)
  }
  if (bl) {
    tally <- c(tally, regrown_vri = 0, regrown_untyped_sum = 0)
  }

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
    pick <- findInterval(nyear - 1, asof) # newest release with asof < next event
    pick_edge <- findInterval(nyear, asof) # ... with asof <= next event
    idv <- purrr::map(ids, function(r) terra::readValues(r, r0, nr, 1, nc))

    vals <- matrix(NA_real_, n, 2 * S)
    stv <- matrix(NA_real_, n, 3)
    ref <- origin <- rep(NA_integer_, n)
    lookup <- function(r, sel) {
      match(idv[[r]][sel], polys[[r]]$FEATURE_ID)
    }
    for (r in seq_len(R)) {
      sel <- which(inside & pick == r)
      if (!length(sel)) {
        next
      }
      m <- lookup(r, sel)
      vals[sel, ] <- polys[[r]]$values[m, , drop = FALSE]
      stv[sel, ] <- polys[[r]]$stand[m, , drop = FALSE]
      ref[sel] <- polys[[r]]$ref_year[m]
      origin[sel] <- polys[[r]]$origin[m]
      tally[paste0('release_asof_', asof[r])] <- tally[paste0('release_asof_', asof[r])] +
        sum(!is.na(m))
    }
    has_vri <- !is.na(vals[, 1])

    last <- rep(NA_integer_, n)
    type <- rep(NA_character_, n)
    b <- band(lst)
    last[b$k - off] <- b$last_year
    type[b$k - off] <- b$type
    regenerating <- !is.na(last) & (yr - last) < regen[type]
    regenerating[is.na(regenerating)] <- FALSE
    survived <- type %in%
      keep_types &
      !is.na(ref) &
      ref > last &
      !is.na(origin) &
      origin < last - age_margin
    standing <- regenerating & survived
    zero <- inside & regenerating & !standing
    # harvest classes: last event a harvest, not an uncut patch; still regenerating or regrown
    cut <- inside & !is.na(type) & type == 'harvest' & !survived
    regrown <- cut & !regenerating
    vals[zero, ] <- 0
    stv[zero, ] <- 0
    if (H || bl) {
      # each class's cells (0/1) and their years since harvest
      cls <- list(regen_last = cut & regenerating, regrown_last = regrown)
      yrs <- list(regen_last = yr - last, regrown_last = yr - last)
      if (any_harvest || bl) {
        # by the last harvest, whatever came after it; uncut patches as above
        lh <- rep(NA_integer_, n)
        bh <- band(lsth)
        lh[bh$k - off] <- bh$last_year
        uncut <- 'harvest' %in%
          keep_types &
          !is.na(lh) &
          !is.na(ref) &
          ref > lh &
          !is.na(origin) &
          origin < lh - age_margin
        cut_any <- inside & !is.na(lh) & !uncut
        regen_any <- cut_any & (yr - lh) < regen[['harvest']]
        cls$regen <- regen_any
        cls$regrown <- cut_any & !regen_any
        yrs$regen <- yrs$regrown <- yr - lh
        if (any_harvest) {
          tally['regen_harvest_any'] <- tally['regen_harvest_any'] + sum(cls$regen)
          tally['regrown_harvest_any'] <- tally['regrown_harvest_any'] + sum(cls$regrown)
        }
      }
    }
    if (H) {
      hx <- do.call(cbind, lapply(hk, function(k) cls[[k]] * 1))
      if (length(harvest_ages)) {
        ages <- do.call(
          cbind,
          lapply(harvest_ages, function(k) {
            ifelse(cls[[k]], yrs[[k]], 0)
          })
        )
        hx <- cbind(hx, ages)
      }
    }

    if (length(stand_values)) {
      has <- !is.na(stv[, 1])
      tv <- ifelse(has, stv[, 1], 0)
      rv <- if (bl) cls$regrown & has else rep(FALSE, n)
      sx <- cbind(tv, has * 1, ifelse(rv, stv[, 2], 0), rv * 1)
      if (bl) {
        tally['regrown_vri'] <- tally['regrown_vri'] + sum(rv)
        tally['regrown_untyped_sum'] <- tally['regrown_untyped_sum'] + sum(stv[rv, 3])
      }
    }

    # cells where allowing a release "as of" the event's own year would change the release
    edge <- which(inside & !zero & pick_edge != pick & pick_edge > 0)
    if (length(edge)) {
      alt <- matrix(NA_real_, length(edge), S)
      for (r in unique(pick_edge[edge])) {
        e <- pick_edge[edge] == r
        alt[e, ] <- polys[[r]]$values[lookup(r, edge[e]), seq_len(S), drop = FALSE]
      }
      cur <- vals[edge, seq_len(S), drop = FALSE]
      change <- rowSums(abs(alt - cur)) / 2 # share of the stand that changes species
      tally['edge_cells'] <- tally['edge_cells'] + length(edge)
      tally['edge_differ'] <- tally['edge_differ'] + sum(is.na(change) | change > 0)
      tally['edge_change_sum'] <- tally['edge_change_sum'] + sum(change, na.rm = TRUE)
    }
    tally['cells'] <- tally['cells'] + sum(inside)
    tally['no_vri'] <- tally['no_vri'] + sum(inside & !has_vri & !zero)
    tally['no_release'] <- tally['no_release'] + sum(inside & pick == 0)
    tally['regen_fire'] <- tally['regen_fire'] + sum(zero & type == 'fire', na.rm = TRUE)
    tally['regen_harvest'] <- tally['regen_harvest'] + sum(zero & type == 'harvest', na.rm = TRUE)
    tally['regrown_harvest'] <- tally['regrown_harvest'] + sum(regrown)
    tally['standing_after_event'] <- tally['standing_after_event'] + sum(inside & standing)

    vals[!inside, ] <- NA
    col <- rep(cc, nr)
    for (v in names(outs)) {
      x <- switch(
        v,
        share = vals[, seq_len(S), drop = FALSE],
        crown = vals[, S + seq_len(S), drop = FALSE],
        harvest = hx,
        stand = sx
      )
      ok <- if (v %in% c('harvest', 'stand')) inside else !is.na(x[, 1])
      cnt <- tabulate(col[ok], nbins = ncc)
      sums <- matrix(0, ncc, ncol(x))
      if (any(ok)) {
        s <- rowsum(x[ok, , drop = FALSE] * 1, col[ok])
        sums[as.integer(rownames(s)), ] <- s
      }
      means <- sums / cnt
      means[cnt == 0, ] <- NA
      terra::writeValues(outs[[v]], cbind(means, ifelse(cnt > 0, cnt, NA)), i, 1)
    }
  }
  for (v in names(outs)) {
    terra::writeStop(outs[[v]])
  }

  gdal_opts <- c('COMPRESS=DEFLATE', 'TILED=YES')
  files <- character()
  for (v in names(outs)) {
    p1 <- terra::rast(tmps[[v]])
    lyr <- switch(v, harvest = h_lyr, stand = s_lyr, species)
    names(p1) <- c(lyr, 'n')
    # the layers to write: (raster, file stem, class or species)
    pieces <- function(p) {
      if (v == 'stand') {
        # ratios of sums: share of cells with VRI that are treed; mean broadleaf share of the
        # regrown cells with VRI
        num <- c(treed = 'treed_sum', broadleaf_regrown = 'bl_sum')
        den <- c(treed = 'vri', broadleaf_regrown = 'regrown_vri')
        return(lapply(stand_values, function(k) {
          a <- terra::ifel(p[[den[[k]]]] > 0, p[[num[[k]]]] / p[[den[[k]]]], NA)
          names(a) <- k
          list(r = a, stem = 'stand_share', lyr = k)
        }))
      }
      if (v != 'harvest') {
        return(lapply(species, function(s) list(r = p[[s]], stem = paste0('species_', v), lyr = s)))
      }
      c(
        lapply(harvest_classes, function(k) list(r = p[[k]], stem = 'harvest_class', lyr = k)),
        lapply(harvest_ages, function(k) {
          # mean years since harvest of the class's cells: sum of years / number of cells
          a <- terra::ifel(p[[k]] > 0, p[[paste0('agesum_', k)]] / p[[k]], NA)
          names(a) <- paste0('age_', k)
          list(r = a, stem = 'harvest_class_age', lyr = k)
        })
      )
    }
    write_pieces <- function(pc, cell) {
      purrr::map_chr(pc, function(x) {
        fmt <- if (cell) '%s_cell_%s_%sm_%d.tif' else '%s_%s_%sm_%d.tif'
        out <- file.path(out_dir, sprintf(fmt, x$stem, x$lyr, res, yr))
        terra::writeRaster(x$r, out, datatype = 'FLT4S', gdal = gdal_opts, overwrite = TRUE)
        out
      })
    }
    for (res in resolutions) {
      p <- if (res == res1) p1 else coarser_props(p1, round(res / res1))
      p <- terra::mask(p[[lyr]], terra::rast(template_file(templates, res)))
      files <- c(files, write_pieces(pieces(p), cell = TRUE))
      w <- window_m[[as.character(res)]]
      if (!is.null(w) && w > 0) {
        # as for land cover: circular weights, NA ignored, edges padded with 0
        wts <- terra::focalMat(p, d = w, type = 'circle')
        pw <- terra::focal(p, wts, na.rm = TRUE, pad = TRUE, padValue = 0)
        files <- c(files, write_pieces(pieces(pw), cell = FALSE))
      }
    }
  }

  summ <- data.table::data.table(year = yr, t(tally))
  summ[, edge_mean_change := if (edge_cells > 0) edge_change_sum / edge_cells else NA_real_]
  summ[, edge_change_sum := NULL]
  if (bl) {
    summ[,
      regrown_untyped_mean := if (regrown_vri > 0) regrown_untyped_sum / regrown_vri else NA_real_
    ]
    summ[, regrown_untyped_sum := NULL]
  }
  sfile <- file.path(out_dir, sprintf('species_summary_%d.csv', yr))
  data.table::fwrite(summ, sfile)
  c(files, sfile)
}

#' @title Index in the finest template of cells numbered in another grid
#' @param cells integer. Cell numbers in `margin` (or `fine`).
#' @param fine SpatRaster. Finest template.
#' @param margin character or NULL. The grid `cells` refer to (NULL = `fine`).
#' @return integer. Cell numbers in `fine`; NA outside it.
#' @keywords internal
#' @noRd
fine_index <- function(cells, fine, margin = NULL) {
  if (!length(cells)) {
    return(integer())
  }
  grid <- if (is.null(margin)) fine else terra::rast(margin)
  base <- terra::res(fine)[1]
  off_row <- round((terra::ymax(grid) - terra::ymax(fine)) / base)
  off_col <- round((terra::xmin(fine) - terra::xmin(grid)) / base)
  row <- (cells - 1) %/% terra::ncol(grid) - off_row
  col <- (cells - 1) %% terra::ncol(grid) - off_col
  ok <- row >= 0 & row < terra::nrow(fine) & col >= 0 & col < terra::ncol(fine)
  out <- as.integer(row * terra::ncol(fine) + col + 1)
  out[!ok] <- NA_integer_
  out
}
