# === Targets: landscape layers -------------------------------------------------
# Comparable to the prepLandscape SpaDES module. One target per row of the
# layer table, layer_files_<name>: the layer's raster file(s), tracked so that a
# changed file reruns that layer's extraction. A row either points to existing
# rasters (path or url) or names a builder (column `build`) that makes the
# layer from source data on the template grids. Builders work one year per
# target, so years can run in parallel (run: workers) and a new year builds
# only that year.
#' @title Targets: landscape layer files
#' @description Rows of the layer table without `build` use existing rasters
#'   (local or downloaded). Rows with `build` are made by the pipeline: first
#'   the template rasters, then the builder's source data and layers.
#' @inheritParams targets_config
#' @return list of targets.
#' @author Julie W. Turner
#' @export
targets_landscape <- function(cfg) {
  if (is.null(cfg$layers) || nrow(cfg$layers) == 0) {
    return(list())
  }
  existing <- cfg$layers[is.na(build)]
  built <- cfg$layers[!is.na(build)]
  # years for built layers with blank first_year or last_year: tracks: min_year
  # and max_year, or (only if one is not set) the steps' years
  out <- if (length(cfg$tracks$min_year) && length(cfg$tracks$max_year)) {
    list(tar_target(layer_years, layer_year_range(cfg_tracks$min_year, cfg_tracks$max_year)))
  } else {
    list(tar_target(
      layer_years,
      layer_year_range(cfg_tracks$min_year, cfg_tracks$max_year, step_years)
    ))
  }
  if (nrow(existing)) {
    out <- c(
      out,
      list(tarchetypes::tar_map(
        values = existing[, .(name, path, url, target_file, archive, first_year, last_year)],
        names = 'name',
        tar_target(
          layer_files,
          get_layer_files(path, url, target_file, archive, first_year, last_year, cfg_paths),
          format = 'file'
        )
      ))
    )
  }
  if (nrow(built)) {
    # web sources (format url) are checked for changes on every run unless
    # run: check_web_files is false, e.g. while the layers are not being remade
    web_cue <- tar_cue(file = !isFALSE(cfg$run$check_web_files))
    # forest age reset by fire and harvest needs both histories
    age <- built[build == 'forest_age']
    # forest age from VRI releases needs each cell's last and next event, as species
    age_vri <- nrow(age) > 0 && identical(cfg$landscape$forest_age$source, 'vri')
    reset <- nrow(age) > 0 &&
      !age_vri &&
      isTRUE(cfg$landscape$forest_age$reset_by_disturbance)
    age_first <- if (reset || age_vri) age$first_year
    # tree species from VRI need both histories too (each cell's last and next event)
    sp <- built[startsWith(build, 'species_')]
    # fire severity needs each cell's most recent fire
    sev <- built[startsWith(build, 'severity_')]
    need_history <- reset || age_vri || nrow(sp) > 0 || nrow(sev) > 0
    if (nrow(sp)) {
      age_first <- c(age_first, sp$first_year)
    }
    if (nrow(sev)) {
      age_first <- c(age_first, sev$first_year)
    }
    out <- c(
      out,
      targets_templates(isTRUE(cfg$locations$study_area$extended$freeze)),
      targets_harvest(
        built,
        web_cue,
        need_history = need_history,
        source = cfg$landscape$harvest$source %||% 'canlad',
        unknown_year = cfg$landscape$harvest$canlad_old$unknown_year,
        year_from = cfg$landscape$harvest$year_from %||% 'previous',
        bc_from_file = bc_cutblocks_from_file(cfg$landscape$harvest$bc_cutblocks)
      ),
      targets_landcover(built, cfg$landscape$landcover$window_m, web_cue),
      targets_disturbance(built, cfg$landscape$disturbance, cfg$config_dir),
      targets_terrain(built, cfg$landscape$terrain, web_cue),
      targets_fire(
        built,
        cfg$landscape$fire,
        need_history = need_history,
        age_first = age_first,
        severity_first = cfg$landscape$fire_severity$first_year %||% 1985L,
        web_cue = web_cue
      ),
      targets_forest_age(
        built,
        cfg$landscape$forest_age,
        web_cue,
        vri_releases(cfg$landscape$species$vri)
      ),
      targets_fire_severity_maps(
        nrow(sev) > 0 || !is.null(cfg$landscape$fire$unburned_dnbr),
        cfg$landscape$fire_severity,
        web_cue
      ),
      targets_fire_severity(built, cfg$landscape$fire_severity, web_cue),
      targets_vri_releases(vri_releases(cfg$landscape$species$vri)),
      targets_events(nrow(sp) > 0 || age_vri, cfg$landscape$events, web_cue),
      targets_species(built, cfg)
    )
  }
  out
}
#' @title Targets: template rasters
#' @description The nested templates, and the finest one with a margin
#'   (`landscape: distance_margin_m`) that distances are measured over.
#' @param freeze logical. Never rerun the templates once built (`locations: study_area: extended: freeze`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_templates <- function(freeze = FALSE) {
  # frozen with the extended study area (locations: study_area: extended: freeze)
  cue <- if (isTRUE(freeze)) tar_cue(mode = 'never') else tar_cue()
  list(
    tar_target(landscape_dir, file.path(cfg_paths$outputs, cfg_project$name, 'landscape')),
    tar_target(
      templates,
      make_templates(
        study_area_extended,
        cfg_template,
        cfg_project$crs,
        cfg_paths,
        file.path(landscape_dir, 'templates')
      ),
      format = 'file',
      cue = cue
    ),
    tar_target(
      template_margin,
      make_margin_template(
        templates[1],
        cfg_margin,
        file.path(landscape_dir, 'templates', 'template_margin.tif')
      ),
      format = 'file',
      cue = cue
    )
  )
}
#' @title Targets: harvest history from CanLaD or BC cutblocks, and the harvest layers
#' @description With `source` "canlad": one target per CanLaD annual map (each
#'   tracked by its web address, so a re-released year reruns only that year),
#'   one for the 1965-1984 maps. With "bc_cutblocks": the record's
#'   last-modified date, the cutblocks read once (see [download_bc_cutblocks()]),
#'   and one target per harvest year putting them on the grid. Then the
#'   combined harvest history, and for each harvest
#'   metric (year, pa, dens, dist) one target per output year building every
#'   resolution asked for, and one `layer_files_<name>` per layer-table row.
#'   A `harvest_pa`, `harvest_dens` or `harvest_dist` row with a `class` uses
#'   that many years as recent, instead of `landscape: harvest: recent_years`.
#' @param built data.table. The layer-table rows with a `build`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @param need_history logical. Make the harvest history even without harvest
#'   rows (forest age uses it).
#' @param source character. `landscape: harvest: source`: "canlad" (default) or
#'   "bc_cutblocks".
#' @param unknown_year integer or NULL. `landscape: harvest: canlad_old:
#'   unknown_year` (see [canlad_old_harvest()]).
#' @param year_from character. `landscape: harvest: year_from` (see
#'   [build_harvest_layers()]).
#' @param bc_from_file logical. BC cutblocks from a file, not a catalogue
#'   record (see `bc_cutblocks_from_file()`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_harvest <- function(
  built,
  web_cue = tar_cue(),
  need_history = FALSE,
  source = 'canlad',
  unknown_year = NULL,
  year_from = 'previous',
  bc_from_file = FALSE
) {
  harv <- built[startsWith(build, 'harvest_') & !startsWith(build, 'harvest_class')]
  if (nrow(harv) == 0 && !need_history) {
    return(list())
  }
  source <- match.arg(source, c('canlad', 'bc_cutblocks'))
  out <- if (source == 'canlad') {
    targets_harvest_canlad(web_cue, unknown_year)
  } else {
    targets_harvest_bc(web_cue, bc_from_file)
  }
  # rows with a window (class) of their own get their own targets and file names
  harv[, key := fifelse(is.na(class) | build == 'harvest_year', build, paste0(build, '_w', class))]
  for (k in unique(harv$key)) {
    rows <- harv[key == k]
    b <- rows$build[1]
    metric <- sub('^harvest_', '', b)
    files_nm <- paste0(k, '_files')
    years_nm <- paste0(k, '_years')
    if (k == b) {
      cmd <- substitute(
        build_harvest_layers(
          harvest_history,
          METRIC,
          RES,
          YEARS,
          cfg_harvest$recent_years,
          templates,
          file.path(landscape_dir, 'harvest'),
          margin = template_margin
        ),
        list(METRIC = metric, RES = sort(unique(rows$resolution)), YEARS = as.symbol(years_nm))
      )
      # only when set, so the command (and existing targets) stay as before otherwise
      if (metric == 'year' && year_from != 'previous') {
        cmd$year_from <- year_from
      }
      prefix <- b
    } else {
      win <- as.integer(rows$class[1])
      cmd <- substitute(
        build_harvest_layers(
          harvest_history,
          METRIC,
          RES,
          YEARS,
          WIN,
          templates,
          file.path(landscape_dir, 'harvest'),
          PREFIX,
          margin = template_margin
        ),
        list(
          METRIC = metric,
          RES = sort(unique(rows$resolution)),
          YEARS = as.symbol(years_nm),
          WIN = win,
          PREFIX = paste0('harvest_w', win)
        )
      )
      prefix <- paste0('harvest_w', win, '_', metric)
    }
    out <- c(
      out,
      list(
        tar_target_raw(years_nm, years_call(rows)),
        tar_target_raw(
          files_nm,
          cmd,
          pattern = substitute(map(YEARS), list(YEARS = as.symbol(years_nm))),
          format = 'file'
        )
      )
    )
    out <- c(out, pick_targets(rows, files_nm, function(i) prefix))
  }
  out
}
#' @title Targets: harvest history from CanLaD
#' @description The CanLaD annual maps and 1965-1984 maps, and `harvest_history`
#'   from them. Target names and commands are those used before the BC cutblock
#'   source was added, so existing projects do not rerun; `harvest_old` passes
#'   `unknown_year` only when it is set, for the same reason.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @param unknown_year integer or NULL (see [canlad_old_harvest()]).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_harvest_canlad <- function(web_cue = tar_cue(), unknown_year = NULL) {
  harvest_old <- if (is.null(unknown_year)) {
    tar_target(
      harvest_old,
      canlad_old_harvest(
        canlad_old_files[1],
        canlad_old_files[2],
        template_margin,
        cfg_harvest$canlad_old$code,
        cfg_access$access,
        cfg_access$cache
      )
    )
  } else {
    tar_target(
      harvest_old,
      canlad_old_harvest(
        canlad_old_files[1],
        canlad_old_files[2],
        template_margin,
        cfg_harvest$canlad_old$code,
        cfg_access$access,
        cfg_access$cache,
        unknown_year = cfg_harvest$canlad_old$unknown_year
      )
    )
  }
  list(
    tar_target(
      canlad_years,
      seq(cfg_harvest$canlad_annual$first_year, cfg_harvest$canlad_annual$last_year)
    ),
    tar_target(
      canlad_annual_file,
      fill_year(cfg_harvest$canlad_annual$url, canlad_years),
      pattern = map(canlad_years),
      format = 'url',
      cue = web_cue
    ),
    tar_target(
      harvest_annual,
      canlad_annual_harvest(
        canlad_annual_file,
        canlad_years,
        template_margin,
        cfg_harvest$canlad_annual$code,
        cfg_access$access,
        cfg_access$cache
      ),
      pattern = map(canlad_annual_file, canlad_years),
      iteration = 'list'
    ),
    tar_target(
      canlad_old_files,
      c(cfg_harvest$canlad_old$type_url, cfg_harvest$canlad_old$year_url),
      format = 'url',
      cue = web_cue
    ),
    harvest_old,
    tar_target(harvest_history, unique(data.table::rbindlist(c(list(harvest_old), harvest_annual))))
  )
}
#' @title Targets: harvest history from BC cutblocks
#' @description From a catalogue record: the record's last-modified date
#'   (checked on every run unless `run: check_web_files` is false) and the
#'   cutblocks read once over the template with a margin (see
#'   [download_bc_cutblocks()]). From a file (`from_file`): the cutblocks read
#'   from the file kept in `paths: input_cache` (see
#'   [read_bc_cutblocks_file()]), not checked on the web again. Then one target
#'   per harvest year putting them on the grid, and `harvest_history` from
#'   those, in the same form as from CanLaD.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @param from_file logical. Read the cutblocks from a file (see
#'   `bc_cutblocks_from_file()`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_harvest_bc <- function(web_cue = tar_cue(), from_file = FALSE) {
  blocks <- if (from_file) {
    list(tar_target(
      harvest_bc_blocks,
      read_bc_cutblocks_file(
        cfg_harvest_bc$path %||% cfg_harvest_bc$url,
        template_margin,
        cfg_project$crs,
        file.path(landscape_dir, 'harvest', 'cutblocks.gpkg'),
        cfg_harvest_bc$year_column %||% 'HARVEST_START_YEAR_CALENDAR',
        target_file = cfg_harvest_bc$target_file,
        layer = cfg_harvest_bc$layer,
        cache = cfg_access$cache
      ),
      format = 'file'
    ))
  } else {
    list(
      tar_target(
        harvest_bc_modified,
        bc_record_modified(cfg_harvest_bc$url),
        cue = tar_cue(mode = if (isTRUE(web_cue$file)) 'always' else 'thorough')
      ),
      tar_target(
        harvest_bc_blocks,
        download_bc_cutblocks(
          cfg_harvest_bc$url,
          template_margin,
          cfg_project$crs,
          file.path(landscape_dir, 'harvest', 'cutblocks.gpkg'),
          cfg_harvest_bc$year_column %||% 'HARVEST_START_YEAR_CALENDAR',
          modified = harvest_bc_modified
        ),
        format = 'file'
      )
    )
  }
  c(
    blocks,
    list(
      tar_target(harvest_bc_years, cutblock_years(harvest_bc_blocks)),
      tar_target(
        harvest_bc_parts,
        cutblock_cells(harvest_bc_blocks, harvest_bc_years, template_margin),
        pattern = map(harvest_bc_years),
        iteration = 'list'
      ),
      tar_target(harvest_history, unique(data.table::rbindlist(harvest_bc_parts)))
    )
  )
}
#' @title Targets: VRI releases on the grid
#' @description For each release in `landscape: species: vri: releases:`, two targets named
#'   by its year: `vri_polygons_<year>`, its polygons over the template with a margin (see
#'   [read_vri_release()]), and `vri_grid_<year>`, its polygon-ID raster and polygon table
#'   (see [vri_release_grid()]). A release's targets depend only on its own source, so adding
#'   a release builds only that one. Releases are not checked for changes on the web: once
#'   downloaded, a release is read from the cache.
#' @param releases data.table from [vri_releases()]; no rows: no targets.
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_vri_releases <- function(releases) {
  if (!nrow(releases)) {
    return(list())
  }
  list(tarchetypes::tar_map(
    values = releases[, .(year, source, target_file, layer)],
    names = 'year',
    tar_target(
      vri_polygons,
      read_vri_release(
        source,
        year,
        template_margin,
        file.path(landscape_dir, 'species', 'vri', sprintf('vri_%d_polygons.gpkg', year)),
        target_file,
        layer,
        cfg_access$cache
      ),
      format = 'file'
    ),
    tar_target(
      vri_grid,
      vri_release_grid(
        vri_polygons,
        year,
        template_margin,
        file.path(landscape_dir, 'species', 'vri')
      ),
      format = 'file'
    )
  ))
}
#' @title Targets: each cell's harvests and fires, and the regrowth settings
#' @description For the layers that need each cell's last and next event (tree species
#'   and forest age from VRI): the settings (`cfg_regrowth`, `cfg_events`) and the table of
#'   each cell's harvests and fires (`disturb_events`, see [disturbance_events()]).
#'   With `landscape: events: stand_replacing:`, the table's fires are those of
#'   [targets_events_fire()] instead of `fire_history`.
#' @param needed logical. Make them.
#' @param ecfg named list. `landscape: events:`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_events <- function(needed, ecfg = NULL, web_cue = tar_cue()) {
  if (!needed) {
    return(list())
  }
  sr <- !is.null(ecfg$stand_replacing)
  c(
    list(
      tar_target(cfg_regrowth, cfg$landscape$regrowth),
      tar_target(cfg_events, cfg$landscape$events),
      if (sr) {
        tar_target(
          disturb_events,
          disturbance_events(harvest_history, events_fire, cfg_events$salvage_years)
        )
      } else {
        tar_target(
          disturb_events,
          disturbance_events(harvest_history, fire_history, cfg_events$salvage_years)
        )
      }
    ),
    if (sr) targets_events_fire(ecfg$stand_replacing, web_cue)
  )
}
#' @title Targets: fires that replaced the stand
#' @description For `landscape: events: stand_replacing:`: the fire outlines on the grid
#'   one year at a time from `check_from` (earlier years together, each cell's last), the
#'   records that confirm them (CanLaD's annual maps, NTEMS, Pre-CanLaD, each only if set)
#'   and `events_fire` (see [stand_replacing_fires()]).
#' @param scfg named list. `landscape: events: stand_replacing:`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_events_fire <- function(scfg, web_cue = tar_cue()) {
  pc <- !is.null(scfg$precanlad)
  cl <- !is.null(scfg$canlad)
  nt <- !is.null(scfg$ntems)
  out <- list(
    tar_target(cfg_stand_replacing, cfg$landscape$events$stand_replacing),
    tar_target(
      events_fire_groups,
      fire_year_groups(fire_polygons, cfg_stand_replacing$check_from %||% 1950L),
      iteration = 'list'
    ),
    tar_target(
      events_fire_outline,
      fire_cells(fire_polygons, events_fire_groups, template_margin),
      pattern = map(events_fire_groups),
      iteration = 'list'
    )
  )
  if (cl) {
    out <- c(
      out,
      list(
        tar_target(
          cfg_events_canlad,
          reading_settings(cfg$landscape$events$stand_replacing$canlad)
        ),
        tar_target(
          events_canlad_years,
          seq(cfg_events_canlad$first_year, cfg_events_canlad$last_year)
        ),
        tar_target(
          events_canlad_file,
          fill_year(cfg_events_canlad$url, events_canlad_years),
          pattern = map(events_canlad_years),
          format = 'url',
          cue = web_cue
        ),
        tar_target(
          events_canlad,
          canlad_annual_harvest(
            events_canlad_file,
            events_canlad_years,
            template_margin,
            cfg_events_canlad$code %||% 1L,
            cfg_access$access,
            cfg_access$cache
          ),
          pattern = map(events_canlad_file, events_canlad_years),
          iteration = 'list'
        )
      )
    )
  }
  if (nt) {
    out <- c(
      out,
      list(
        tar_target(cfg_events_ntems, reading_settings(cfg$landscape$events$stand_replacing$ntems)),
        tar_target(
          events_ntems,
          ntems_fire_cells(
            cfg_events_ntems$url,
            template_margin,
            cfg_events_ntems$target_file,
            cfg_events_ntems$first_year %||% 1985L,
            cfg_events_ntems$last_year %||% 2022L,
            cfg_access$access,
            cfg_access$cache
          )
        )
      )
    )
  }
  if (pc) {
    out <- c(
      out,
      list(
        tar_target(
          cfg_events_precanlad,
          reading_settings(cfg$landscape$events$stand_replacing$precanlad)
        ),
        tar_target(
          events_precanlad_files,
          c(cfg_events_precanlad$type_url, cfg_events_precanlad$year_url),
          format = 'url',
          cue = web_cue
        ),
        tar_target(
          events_precanlad,
          canlad_old_harvest(
            events_precanlad_files[1],
            events_precanlad_files[2],
            template_margin,
            cfg_events_precanlad$code %||% 2L,
            cfg_access$access,
            cfg_access$cache,
            unknown_year = cfg_events_precanlad$unknown_year
          )
        )
      )
    )
  }
  c(
    out,
    list(
      tar_target_raw(
        'events_fire',
        substitute(
          stand_replacing_fires(
            data.table::rbindlist(events_fire_outline),
            canlad = CL,
            ntems = NT,
            precanlad = PC,
            no_outline = NO,
            check_from = cfg_stand_replacing$check_from %||% 1950L,
            landsat_from = cfg_stand_replacing$landsat_from %||% 1985L,
            canlad_after = cfg_stand_replacing$canlad$years_after %||% 1L,
            ntems_within = cfg_stand_replacing$ntems$within_years %||% 1L,
            precanlad_within = cfg_stand_replacing$precanlad$within_years %||% 1L,
            precanlad_alone = isTRUE(cfg_stand_replacing$precanlad$alone)
          ),
          list(
            CL = if (cl) quote(data.table::rbindlist(events_canlad)),
            NT = if (nt) quote(events_ntems),
            PC = if (pc) quote(events_precanlad),
            NO = if (isTRUE(scfg$no_outline)) quote(fire_no_outline)
          )
        )
      )
    )
  )
}
#' @title Targets: yearly tree species layers from VRI releases
#' @description With species rows in the layer table (`species_share`, `species_share_cell`,
#'   `species_crown`, `species_crown_cell`; `class` = model species), and optionally harvest
#'   class rows (`harvest_class`, `harvest_class_cell`, and their mean years since harvest
#'   `harvest_class_age`, `harvest_class_age_cell`; `class` = regen, regrown, regen_last or
#'   regrown_last), and stand rows (`stand_share`, `stand_share_cell`; `class` = treed or
#'   broadleaf_regrown), built in
#'   the same pass: the settings
#'   (`cfg_species`), the species crosswalk file, then (with [targets_events()]'s
#'   `cfg_regrowth` and `disturb_events`) one target per year building every species, value and resolution asked for (see
#'   [build_species_year()]), and one `layer_files_<name>` per row.
#' @param built data.table. The layer-table rows with a `build`.
#' @param cfg named list. All settings.
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_species <- function(built, cfg) {
  rows <- built[
    startsWith(build, 'species_') |
      startsWith(build, 'harvest_class') |
      startsWith(build, 'stand_share')
  ]
  if (!any(startsWith(rows$build, 'species_'))) {
    return(list())
  }
  hc <- sort(unique(rows[build %in% c('harvest_class', 'harvest_class_cell')]$class))
  ha <- sort(unique(rows[startsWith(build, 'harvest_class_age')]$class))
  sv <- sort(unique(rows[startsWith(build, 'stand_share')]$class))
  rel <- vri_releases(cfg$landscape$species$vri)
  grids <- as.call(c(quote(list), purrr::map(paste0('vri_grid_', rel$year), as.symbol)))
  build_call <- substitute(
    build_species_year(
      GRIDS,
      ASOF,
      species_years,
      disturb_events,
      species_crosswalk_file,
      SPECIES,
      cfg_regrowth,
      RES,
      cfg_species$window_m,
      templates,
      file.path(landscape_dir, 'species', cfg_species$source),
      margin = template_margin
    ),
    list(
      GRIDS = grids,
      ASOF = rel$asof,
      SPECIES = sort(unique(rows[startsWith(build, 'species_')]$class)),
      RES = sort(unique(rows$resolution))
    )
  )
  # harvest classes only when asked for, so other projects' commands do not change
  if (length(hc)) {
    build_call$harvest_classes <- hc
  }
  if (length(ha)) {
    build_call$harvest_ages <- ha
  }
  if (length(sv)) {
    build_call$stand_values <- sv
  }
  out <- list(
    tar_target(cfg_species, cfg$landscape$species[c('source', 'window_m')]),
    tar_target_raw('species_crosswalk_file', cfg$landscape$species$crosswalk, format = 'file'),
    tar_target_raw('species_years', years_call(rows)),
    tar_target_raw(
      'species_files',
      build_call,
      pattern = quote(map(species_years)),
      format = 'file'
    )
  )
  # a windowed row at a resolution without a moving window uses the cell values
  windows <- window_resolutions(cfg$landscape$species$window_m)
  prefix <- function(i) {
    b <- rows$build[i]
    if (!endsWith(b, '_cell') && !as.character(rows$resolution[i]) %in% windows) {
      b <- paste0(b, '_cell')
    }
    paste0(b, '_', rows$class[i])
  }
  c(out, pick_targets(rows, 'species_files', prefix))
}
#' @title Targets: yearly land-cover proportions
#' @description One target per year of the land-cover source (SCANFI v3 or
#'   NTEMS VLCE2, `landscape: landcover: source`), each tracked by its web
#'   address and building every class at every resolution asked for, then one
#'   `layer_files_<name>` per layer-table row.
#' @param built data.table. The layer-table rows with a `build`.
#' @param window_m named list. `landscape: landcover: window_m`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_landcover <- function(built, window_m, web_cue = tar_cue()) {
  lc <- built[build %in% c('landcover', 'landcover_cell')]
  if (nrow(lc) == 0) {
    return(list())
  }
  out <- list(
    tar_target_raw('landcover_years', years_call(lc)),
    tar_target(landcover_source, cfg_landcover[[cfg_landcover$source]]),
    tar_target(
      landcover_file,
      fill_year(landcover_source$url, landcover_years),
      pattern = map(landcover_years),
      format = 'url',
      cue = web_cue
    ),
    tar_target_raw(
      'landcover_files',
      substitute(
        build_landcover_year(
          landcover_file,
          landcover_years,
          landcover_source$classes,
          RES,
          cfg_landcover$window_m,
          templates,
          file.path(landscape_dir, 'landcover', cfg_landcover$source),
          cfg_access$access,
          cfg_access$cache,
          landcover_source$archive_file
        ),
        list(RES = sort(unique(lc$resolution)))
      ),
      pattern = quote(map(landcover_file, landcover_years)),
      format = 'file'
    )
  )
  # a `landcover` row at a resolution without a moving window uses the cell proportions
  windows <- window_resolutions(window_m)
  prefix <- function(i) {
    if (lc$build[i] == 'landcover' && as.character(lc$resolution[i]) %in% windows) {
      paste0('landcover_', lc$class[i])
    } else {
      paste0('landcover_cell_', lc$class[i])
    }
  }
  c(out, pick_targets(lc, 'landcover_files', prefix))
}
#' @title Targets: human disturbance layers
#' @description For each lookup table and source in `landscape: disturbance:`,
#'   a download target (downloading only files not already in the input
#'   cache, or every run with `refresh: true` on that source or lookup)
#'   and, per source, its features sorted into categories. Then for each
#'   category in the layer table: the disturbed 30 m cells and their years, the
#'   years in which they change, and for each metric (dist, pa, dens) one target
#'   per such year, building every resolution asked for. `disturb_summary`
#'   counts the features of each type that went into each category, written
#'   to outputs/<project>/disturbance_summary.csv. `disturb_uncovered` lists
#'   the kinds of feature that no rule or crosswalk row covers in
#'   outputs/<project>/disturbance_uncovered.csv and stops if there are any
#'   ([check_disturbance_coverage()]); the layers wait for it. Each source's settings
#'   are written into its own targets, so changing one source's rules reruns
#'   only that source. Each area in `areas:` (polygons that files can be
#'   clipped to) gets a file target, `disturb_area_<name>`, read in place
#'   (`path`) or downloaded (`url`).
#' @param built data.table. The layer-table rows with a `build`.
#'
#'   With `yukon_merge: build: true`, one download target per Yukon input,
#'   file targets for its patch and fix tables, and `yukon_merged`
#'   ([merge_yukon_disturbance()]), whose files the sources with `from:
#'   yukon_merge` read (through `yukon_final`) instead of their download. With
#'   `border_check:`, `yukon_border_check` compares the merged Yukon lines with
#'   the neighbours' at the borders ([check_yukon_borders()]), written by
#'   `yukon_border_check_files`, and `yukon_final` gives Yukon roads meeting a
#'   neighbour road its year ([apply_border_years()]).
#' @param dcfg named list. `landscape: disturbance:`.
#' @param config_dir character. Folder of the settings files (for the Yukon tables).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_disturbance <- function(built, dcfg, config_dir = 'config') {
  rows <- built[startsWith(build, 'disturb_')]
  if (nrow(rows) == 0) {
    return(list())
  }
  download <- function(nm, url, files, folder, refresh) {
    refresh <- isTRUE(refresh)
    tar_target_raw(
      nm,
      substitute(
        download_disturbance(
          URL,
          FILES,
          file.path(cfg_access$cache, 'disturbance', FOLDER),
          REFRESH
        ),
        list(URL = url, FILES = files, FOLDER = folder, REFRESH = refresh)
      ),
      format = 'file',
      cue = tar_cue(mode = if (refresh) 'always' else 'thorough')
    )
  }
  out <- list()
  for (nm in names(dcfg$lookups)) {
    lk <- dcfg$lookups[[nm]]
    out <- c(
      out,
      list(download(paste0('disturb_lookup_', nm), lk$url, lk$target_file, nm, lk$refresh))
    )
  }
  # areas files can be clipped to: a folder on this computer, or a download
  for (nm in names(dcfg$areas)) {
    ar <- dcfg$areas[[nm]]
    ar_nm <- paste0('disturb_area_', nm)
    out <- c(
      out,
      list(
        if (!nzchar(ar$url %||% '') && nzchar(ar$path %||% '')) {
          tar_target_raw(
            ar_nm,
            substitute(
              local_disturbance(PATH, FILE, cfg_paths),
              list(PATH = ar$path, FILE = ar$file)
            ),
            format = 'file'
          )
        } else {
          download(ar_nm, ar$url, ar$file, file.path('areas', nm), ar$refresh)
        }
      )
    )
  }
  # merged Yukon disturbance, built from its inputs (R/yukon_disturbance.R)
  ym <- dcfg$yukon_merge
  merged <- isTRUE(ym$build)
  if (merged) {
    for (nm in names(ym$inputs)) {
      inp <- ym$inputs[[nm]]
      out <- c(
        out,
        list(download(
          paste0('yukon_input_', nm),
          inp$url,
          inp$file,
          file.path('yukon_merge', nm),
          inp$refresh
        ))
      )
    }
    tables <- list(yukon_patches_file = ym$patches, yukon_fixes_file = ym$fixes)
    for (nm in names(tables)) {
      if (!is.null(tables[[nm]])) {
        out <- c(
          out,
          list(tar_target_raw(nm, file.path(config_dir, tables[[nm]]), format = 'file'))
        )
      }
    }
    inputs <- as.call(c(
      quote(list),
      stats::setNames(
        purrr::map(paste0('yukon_input_', names(ym$inputs)), as.symbol),
        names(ym$inputs)
      )
    ))
    out <- c(
      out,
      list(tar_target_raw(
        'yukon_merged',
        substitute(
          merge_yukon_disturbance(
            INPUTS,
            YM,
            PATCHES,
            FIXES,
            cfg_project$crs,
            file.path(cfg_paths$outputs, cfg_project$name, 'derived', 'merge')
          ),
          list(
            INPUTS = inputs,
            YM = ym[setdiff(names(ym), c('inputs', 'build', 'upload_folder', 'patches', 'fixes'))],
            PATCHES = if (!is.null(ym$patches)) quote(yukon_patches_file),
            FIXES = if (!is.null(ym$fixes)) quote(yukon_fixes_file)
          )
        ),
        format = 'file'
      ))
    )
  }
  features <- character()
  for (nm in names(dcfg$sources)) {
    src <- dcfg$sources[[nm]]
    dl_nm <- paste0('disturb_download_', nm)
    ft_nm <- paste0('disturb_features_', nm)
    used <- unique(unlist(purrr::map(src$files, function(f) f$lookup$table)))
    # recycle0: no lookup tables gives list(), not a call naming disturb_lookup_
    lookups <- as.call(c(
      quote(list),
      stats::setNames(purrr::map(paste0('disturb_lookup_', used, recycle0 = TRUE), as.symbol), used)
    ))
    clipped <- unique(unlist(purrr::map(src$files, function(f) f$clip$area)))
    areas <- as.call(c(
      quote(list),
      stats::setNames(
        purrr::map(paste0('disturb_area_', clipped, recycle0 = TRUE), as.symbol),
        clipped
      )
    ))
    from_merge <- merged && identical(src$from, 'yukon_merge')
    # the files wanted from the download, in a subfolder of it if the source says so
    dl_files <- unique(purrr::map_chr(src$files, 'file'))
    if (!is.null(src$subfolder)) {
      dl_files <- file.path(src$subfolder, dl_files)
    }
    # a folder on this computer instead of a download (a url wins, as in get_source())
    local <- !from_merge && !nzchar(src$url %||% '') && nzchar(src$path %||% '')
    if (local) {
      out <- c(
        out,
        list(tar_target_raw(
          dl_nm,
          substitute(
            local_disturbance(PATH, FILES, cfg_paths),
            list(PATH = src$path, FILES = dl_files)
          ),
          format = 'file'
        ))
      )
    } else if (!from_merge) {
      out <- c(
        out,
        list(download(dl_nm, src$url, dl_files, nm, src$refresh))
      )
    }
    # big or yearly sources: each file read by its own target, then sorted in a quick step
    if (!from_merge && reads_each_file(src)) {
      labs <- disturbance_file_labels(src$files)
      reads <- character()
      for (k in seq_along(src$files)) {
        fs <- src$files[[k]]
        file_nm <- paste0('disturb_file_', nm, '_', labs[k])
        read_nm <- paste0('disturb_read_', nm, '_', labs[k])
        how <- fs[intersect(c('file', 'layer', 'sql_where', 'organize_polygons'), names(fs))]
        how$crs <- fs$crs %||% src$crs
        out <- c(
          out,
          list(
            tar_target_raw(
              file_nm,
              substitute(
                pick_disturbance_file(DL, FILE),
                list(DL = as.symbol(dl_nm), FILE = fs$file)
              ),
              format = 'file'
            ),
            tar_target_raw(
              read_nm,
              substitute(
                read_disturbance_file(
                  PICKED,
                  HOW,
                  template_margin,
                  file.path(landscape_dir, 'disturbance', 'read', NM, FILE)
                ),
                list(
                  PICKED = as.symbol(file_nm),
                  HOW = how,
                  NM = nm,
                  FILE = paste0(labs[k], '.gpkg')
                )
              ),
              format = 'file'
            )
          )
        )
        reads <- c(reads, read_nm)
      }
      # the settings that say where the files are, or how to read them, are left out, so
      # changing them reruns only the steps above
      sorting <- src[setdiff(
        names(src),
        c('url', 'path', 'refresh', 'subfolder', 'read_each_file')
      )]
      sorting$files <- purrr::map(sorting$files, function(f) {
        f[setdiff(names(f), c('layer', 'sql_where', 'organize_polygons', 'crs'))]
      })
      sort_call <- substitute(
        sort_disturbance_features(
          READS,
          SRC,
          LOOKUPS,
          cfg_project$crs,
          file.path(landscape_dir, 'disturbance', FILE)
        ),
        list(
          READS = as.call(c(quote(c), purrr::map(reads, as.symbol))),
          SRC = sorting,
          LOOKUPS = lookups,
          FILE = paste0('features_', nm, '.gpkg')
        )
      )
      if (length(clipped) > 0) {
        sort_call$areas <- areas
      }
      out <- c(out, list(tar_target_raw(ft_nm, sort_call, format = 'file')))
      features <- c(features, ft_nm)
      next
    }
    prep <- substitute(
      prep_disturbance_features(
        DL,
        SRC,
        LOOKUPS,
        template_margin,
        cfg_project$crs,
        file.path(landscape_dir, 'disturbance', FILE)
      ),
      list(
        DL = if (from_merge) quote(yukon_final) else as.symbol(dl_nm),
        SRC = if (from_merge) src[setdiff(names(src), 'url')] else src,
        LOOKUPS = lookups,
        FILE = paste0('features_', nm, '.gpkg')
      )
    )
    # only sources that clip name their areas, so the others' commands (and results) stay as
    # they were
    if (length(clipped) > 0) {
      prep$areas <- areas
    }
    out <- c(out, list(tar_target_raw(ft_nm, prep, format = 'file')))
    features <- c(features, ft_nm)
  }
  all_features <- as.call(c(quote(c), purrr::map(features, as.symbol)))
  # roads from lines dated by strips (road_builder:): its category's layers use the built
  # roads in place of the lines' and strips' features of that category
  rb <- dcfg$road_builder
  rb_features <- NULL
  if (!is.null(rb)) {
    used <- c(rb$lines, unlist(rb$strips))
    unknown <- setdiff(used, names(dcfg$sources))
    if (length(rb$lines) != 1 || length(unknown) > 0) {
      stop(
        'road_builder: lines must name one disturbance source, and strips sources; ',
        'not sources: ',
        paste(unknown, collapse = ', '),
        call. = FALSE
      )
    }
    out <- c(
      out,
      list(tar_target_raw(
        'disturb_road_builder',
        substitute(
          {
            disturb_uncovered
            build_roads(
              LINES,
              STRIPS,
              template_margin,
              RB,
              file.path(landscape_dir, 'disturbance', 'road_builder.gpkg')
            )
          },
          list(
            LINES = as.symbol(paste0('disturb_features_', rb$lines)),
            STRIPS = as.call(c(
              quote(c),
              purrr::map(paste0('disturb_features_', unlist(rb$strips)), as.symbol)
            )),
            RB = rb[setdiff(names(rb), c('lines', 'strips'))]
          )
        ),
        format = 'file'
      ))
    )
    rb_features <- as.call(c(
      quote(c),
      quote(disturb_road_builder),
      purrr::map(setdiff(features, paste0('disturb_features_', used)), as.symbol)
    ))
  }
  out <- c(
    out,
    list(
      tar_target_raw(
        'disturb_summary',
        substitute(summarize_disturbance(FEATURES), list(FEATURES = all_features))
      ),
      tar_target_raw(
        'disturb_summary_file',
        quote(write_disturbance_summary(
          disturb_summary,
          file.path(cfg_paths$outputs, cfg_project$name)
        )),
        format = 'file'
      ),
      tar_target_raw(
        'disturb_uncovered',
        quote(check_disturbance_coverage(
          disturb_summary,
          file.path(cfg_paths$outputs, cfg_project$name)
        )),
        format = 'file'
      )
    )
  )
  if (!is.null(dcfg$combined)) {
    named <- as.call(c(
      quote(c),
      stats::setNames(purrr::map(features, as.symbol), sub('^disturb_features_', '', features))
    ))
    out <- c(
      out,
      list(tar_target_raw(
        'disturb_combined',
        substitute(
          combine_disturbance_features(
            FEATURES,
            CB,
            file.path(cfg_paths$outputs, cfg_project$name, 'derived', 'combined')
          ),
          list(FEATURES = named, CB = dcfg$combined[setdiff(names(dcfg$combined), 'upload_folder')])
        ),
        format = 'file'
      ))
    )
  }
  bc <- dcfg$border_check
  if (merged && is.null(bc)) {
    out <- c(
      out,
      list(tar_target_raw(
        'yukon_final',
        quote(
          apply_border_years(
            yukon_merged,
            NULL,
            list(),
            file.path(cfg_paths$outputs, cfg_project$name, 'derived')
          )
        ),
        format = 'file'
      ))
    )
  }
  if (merged && !is.null(bc)) {
    nb <- names(bc$sources)
    feats <- as.call(c(
      quote(c),
      stats::setNames(purrr::map(paste0('disturb_features_', nb), as.symbol), nb)
    ))
    out <- c(
      out,
      list(
        download(
          'yukon_input_borders',
          bc$borders$url,
          bc$borders$file,
          file.path('yukon_merge', 'borders'),
          bc$borders$refresh
        ),
        tar_target_raw(
          'yukon_border_check',
          substitute(
            check_yukon_borders(
              yukon_merged[1],
              FEATS,
              yukon_input_borders[1],
              BC,
              cfg_project$crs
            ),
            list(FEATS = feats, BC = bc[setdiff(names(bc), 'borders')])
          )
        ),
        tar_target_raw(
          'yukon_border_check_files',
          quote(write_border_check(
            yukon_border_check,
            file.path(cfg_paths$outputs, cfg_project$name, 'derived')
          )),
          format = 'file'
        ),
        # Yukon roads meeting a neighbour's road with a known year take that year
        tar_target_raw(
          'yukon_final',
          substitute(
            apply_border_years(
              yukon_merged,
              yukon_border_check,
              BC,
              file.path(cfg_paths$outputs, cfg_project$name, 'derived')
            ),
            list(BC = bc[setdiff(names(bc), 'borders')])
          ),
          format = 'file'
        )
      )
    )
  }
  for (cl in unique(rows$class)) {
    cr <- rows[class == cl]
    hist_nm <- paste0('disturb_history_', cl)
    years_nm <- paste0('disturb_years_', cl)
    out <- c(
      out,
      list(
        # after the coverage check, so no layer is built while features are left out
        tar_target_raw(
          hist_nm,
          substitute(
            {
              disturb_uncovered
              disturbance_cells(FEATURES, CL, template_margin)
            },
            list(
              FEATURES = if (!is.null(rb) && cl == (rb$category %||% 'road')) {
                rb_features
              } else {
                all_features
              },
              CL = cl
            )
          )
        ),
        tar_target_raw(
          years_nm,
          substitute(
            disturbance_years(H, FY, LY),
            list(
              H = as.symbol(hist_nm),
              FY = year_bound(cr$first_year, 1),
              LY = year_bound(cr$last_year, 2)
            )
          )
        )
      )
    )
    for (b in unique(cr$build)) {
      metric <- sub('^disturb_', '', b)
      files_nm <- paste0('disturb_', metric, '_', cl, '_files')
      out <- c(
        out,
        list(
          tar_target_raw(
            files_nm,
            substitute(
              build_disturbance_layers(
                H,
                METRIC,
                RES,
                YEARS,
                templates,
                file.path(landscape_dir, 'disturbance'),
                PREFIX,
                template_margin
              ),
              list(
                H = as.symbol(hist_nm),
                METRIC = metric,
                RES = sort(unique(cr[build == b]$resolution)),
                YEARS = as.symbol(years_nm),
                PREFIX = paste0('disturb_', cl)
              )
            ),
            pattern = substitute(map(YEARS), list(YEARS = as.symbol(years_nm))),
            format = 'file'
          )
        )
      )
      out <- c(
        out,
        pick_targets(
          cr[build == b],
          files_nm,
          function(i) paste0('disturb_', cl, '_', metric),
          fill = TRUE
        )
      )
    }
  }
  out
}
#' @title Targets: terrain layers
#' @description The elevation model (NRCan MRDEM-30, tracked by its web
#'   address, or your own raster), then elevation and northness at every
#'   resolution asked for, and one `layer_files_<name>` per layer-table row.
#' @param built data.table. The layer-table rows with a `build`.
#' @param tcfg named list. `landscape: terrain:`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_terrain <- function(built, tcfg, web_cue = tar_cue()) {
  rows <- built[build %in% c('elevation', 'northness')]
  if (nrow(rows) == 0) {
    return(list())
  }
  src <- if (identical(tcfg$source, 'mrdem')) {
    tar_target(terrain_source, cfg_terrain$mrdem$url, format = 'url', cue = web_cue)
  } else {
    tar_target_raw(
      'terrain_source',
      substitute(get_source(SRC, cfg_paths)[1], list(SRC = tcfg$source)),
      format = 'file'
    )
  }
  out <- list(
    src,
    tar_target_raw(
      'terrain_files',
      substitute(
        build_terrain_layers(
          terrain_source,
          templates,
          template_margin,
          RES,
          cfg_terrain$northness,
          file.path(landscape_dir, 'terrain'),
          cfg_terrain$access,
          cfg_access$cache
        ),
        list(RES = sort(unique(rows$resolution)))
      ),
      format = 'file'
    )
  )
  c(out, pick_targets(rows, 'terrain_files', function(i) paste0('terrain_', rows$build[i])))
}

#' @title Targets: fire history and the fire layers
#' @description Downloads NBAC and (unless `pre1972: false`) the NFDB fires
#'   before 1972, keeps the fires in the template's area, puts each year's fires
#'   onto the 30 m grid (those up to the first year built together, later
#'   years one target each, in parallel), then for each fire
#'   metric and window of years one target per output year, and one
#'   `layer_files_<name>` per layer-table row. The window of a `fire_pa`,
#'   `fire_dens` or `fire_dist` row is its `class` (years), or `landscape:
#'   fire: recent_years`.
#' @param built data.table. The layer-table rows with a `build`.
#' @param fcfg named list. `landscape: fire:`.
#' @param need_history logical. Make the fire history even without fire rows
#'   (forest age uses it).
#' @param age_first integer or NULL. With forest age reset by disturbance: the
#'   forest age rows' first years (NA = the layer year range's first).
#' @param severity_first integer. First fire year CanLaBS covers (for `unburned_dnbr`).
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`), for the
#'   CanLaD maps of `no_outline`.
#' @return list of targets. With `unburned_dnbr`, unburned cells are left out of the
#'   history (see [fire_cells()]); with `no_outline`, fires CanLaD and NTEMS agree on with no
#'   outline are added (see [targets_fire_no_outline()]).
#' @keywords internal
#' @noRd
targets_fire <- function(
  built,
  fcfg,
  need_history = FALSE,
  age_first = NULL,
  severity_first = 1985L,
  web_cue = tar_cue()
) {
  rows <- built[startsWith(build, 'fire_')]
  if (nrow(rows) == 0 && !need_history) {
    return(list())
  }
  rows[,
    window := fifelse(
      build == 'fire_year',
      NA_integer_,
      as.integer(fifelse(is.na(class), as.character(fcfg$recent_years), class))
    )
  ]
  # every layer needs only each cell's most recent fire up to its year, so fires
  # up to the first year built go onto the grid together, later years one by one
  first <- year_bound(c(rows$first_year, age_first), 1)
  # leaving out unburned cells needs one group per year from CanLaBS's first year, so an
  # older fire shows where a later one is left out
  mask <- !is.null(fcfg$unburned_dnbr)
  # first is a call when the rows leave their years to the layer years: then the target
  # works the cutoff out
  sf <- as.integer(severity_first)
  cutoff <- if (!mask) {
    substitute(FIRST + 1L, list(FIRST = first))
  } else if (is.numeric(first)) {
    min(first + 1L, sf)
  } else {
    substitute(min(FIRST + 1L, SF), list(FIRST = first, SF = sf))
  }
  nfdb <- !isFALSE(fcfg$pre1972)
  out <- list(
    tar_target_raw(
      'fire_nbac_download',
      substitute(
        download_fire(URL, FILE, file.path(cfg_access$cache, 'fire', 'nbac')),
        list(URL = fcfg$nbac$url, FILE = fcfg$nbac$target_file)
      ),
      format = 'file'
    ),
    if (nfdb) {
      tar_target_raw(
        'fire_nfdb_download',
        substitute(
          download_fire(URL, FILE, file.path(cfg_access$cache, 'fire', 'nfdb')),
          list(URL = fcfg$nfdb$url, FILE = fcfg$nfdb$target_file)
        ),
        format = 'file'
      )
    },
    tar_target_raw(
      'fire_polygons',
      substitute(
        prep_fire_polygons(
          fire_nbac_download,
          NFDB,
          template_margin,
          cfg_project$crs,
          file.path(landscape_dir, 'fire', 'fires.gpkg')
        ),
        list(NFDB = if (nfdb) quote(fire_nfdb_download) else NULL)
      ),
      format = 'file'
    ),
    tar_target_raw(
      'fire_groups',
      if (mask) {
        substitute(fire_year_groups(fire_polygons, CUT), list(CUT = cutoff))
      } else {
        substitute(fire_year_groups(fire_polygons, FIRST + 1L), list(FIRST = first))
      },
      iteration = 'list'
    ),
    if (mask) {
      tar_target_raw(
        'fire_history_parts',
        substitute(
          fire_cells(
            fire_polygons,
            fire_groups,
            template_margin,
            unburned = list(
              maps = fire_severity_maps,
              dnbr = DNBR,
              first_year = SF
            )
          ),
          list(DNBR = fcfg$unburned_dnbr, SF = as.integer(severity_first))
        ),
        pattern = quote(map(fire_groups)),
        iteration = 'list'
      )
    } else {
      tar_target(
        fire_history_parts,
        fire_cells(fire_polygons, fire_groups, template_margin),
        pattern = map(fire_groups),
        iteration = 'list'
      )
    },
    if (is.null(fcfg$no_outline)) {
      tar_target(fire_history, unique(data.table::rbindlist(fire_history_parts)))
    }
  )
  if (!is.null(fcfg$no_outline)) {
    out <- c(out, targets_fire_no_outline(web_cue))
  }
  out <- Filter(Negate(is.null), out)
  if (nrow(rows) == 0) {
    return(out)
  }
  rows[, key := fifelse(is.na(window), build, paste0(build, '_w', window))]
  for (k in unique(rows$key)) {
    kr <- rows[key == k]
    metric <- sub('^fire_', '', kr$build[1])
    win <- kr$window[1]
    prefix <- if (is.na(win)) 'fire' else paste0('fire_w', win)
    files_nm <- paste0(k, '_files')
    years_nm <- paste0(k, '_years')
    cmd <- substitute(
      build_harvest_layers(
        fire_history,
        METRIC,
        RES,
        YEARS,
        WIN,
        templates,
        file.path(landscape_dir, 'fire'),
        PREFIX,
        margin = template_margin
      ),
      list(
        METRIC = metric,
        RES = sort(unique(kr$resolution)),
        YEARS = as.symbol(years_nm),
        WIN = if (is.na(win)) Inf else win,
        PREFIX = prefix
      )
    )
    # only when set, so the command (and existing targets) stay as before otherwise
    year_from <- fcfg$year_from %||% 'previous'
    if (metric == 'year' && year_from != 'previous') {
      cmd$year_from <- year_from
    }
    out <- c(
      out,
      list(
        tar_target_raw(years_nm, years_call(kr)),
        tar_target_raw(
          files_nm,
          cmd,
          pattern = substitute(map(YEARS), list(YEARS = as.symbol(years_nm))),
          format = 'file'
        )
      )
    )
    out <- c(out, pick_targets(kr, files_nm, function(i) paste0(prefix, '_', metric)))
  }
  out
}

#' @title Targets: yearly forest age
#' @description The forest age maps needed (`landscape: forest_age: source`,
#'   SCANFI every 5 years or NTEMS 2019), each tracked by its web address and
#'   put onto the finest template, then one target per year building every
#'   resolution asked for, and one `layer_files_<name>` per layer-table row.
#'   With `reset_by_disturbance`, uses the fire and harvest histories.
#' @param built data.table. The layer-table rows with a `build`.
#' @param acfg named list. `landscape: forest_age:`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @param releases data.table or NULL. From [vri_releases()], for `source: vri`.
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_forest_age <- function(built, acfg, web_cue = tar_cue(), releases = NULL) {
  rows <- built[build == 'forest_age']
  if (nrow(rows) == 0) {
    return(list())
  }
  if (identical(acfg$source, 'vri')) {
    return(targets_forest_age_vri(rows, acfg, web_cue, releases))
  }
  resets <- if (isTRUE(acfg$reset_by_disturbance)) {
    quote(unique(data.table::rbindlist(list(harvest_history, fire_history))))
  } else {
    quote(NULL)
  }
  out <- list(
    tar_target_raw(
      'cfg_forest_age_map',
      substitute(cfg$landscape$forest_age[[S]], list(S = acfg$source))
    ),
    tar_target_raw(
      'forest_age_map_years',
      substitute(
        age_maps_used(unlist(cfg_forest_age_map$years), FY, LY),
        list(FY = year_bound(rows$first_year, 1), LY = year_bound(rows$last_year, 2))
      )
    ),
    tar_target(
      forest_age_map_file,
      fill_year(cfg_forest_age_map$url, forest_age_map_years),
      pattern = map(forest_age_map_years),
      format = 'url',
      cue = web_cue
    ),
    tar_target_raw(
      'forest_age_maps',
      substitute(
        prep_forest_age_map(
          forest_age_map_file,
          templates,
          file.path(
            landscape_dir,
            'forest_age',
            SRC,
            paste0('map_', forest_age_map_years, '.tif')
          ),
          cfg_forest_age_map$archive_file,
          isTRUE(cfg_forest_age_map$zero_is_na),
          cfg_access$access,
          cfg_access$cache
        ),
        list(SRC = acfg$source)
      ),
      pattern = quote(map(forest_age_map_file, forest_age_map_years)),
      format = 'file'
    ),
    tar_target_raw('forest_age_resets', resets),
    tar_target_raw('forest_age_years', years_call(rows)),
    tar_target_raw(
      'forest_age_files',
      substitute(
        build_forest_age_year(
          forest_age_maps,
          forest_age_map_years,
          forest_age_years,
          forest_age_resets,
          RES,
          templates,
          file.path(landscape_dir, 'forest_age', cfg_forest_age$source),
          margin = template_margin
        ),
        list(RES = sort(unique(rows$resolution)))
      ),
      pattern = quote(map(forest_age_years)),
      format = 'file'
    )
  )
  c(out, pick_targets(rows, 'forest_age_files', function(i) 'forest_age'))
}
#' @title Targets: yearly forest age from VRI releases
#' @description For `landscape: forest_age: source: vri`: with `vri: fallback:` (e.g.
#'   `scanfi`), that source's age maps needed (as for `source: scanfi`, kept under its own
#'   folder), then one target per year building every resolution asked for (see
#'   [build_forest_age_vri_year()], with the VRI release grids, `disturb_events` and
#'   `cfg_regrowth`), and one `layer_files_<name>` per layer-table row.
#' @param rows data.table. The `forest_age` rows of the layer table.
#' @param acfg named list. `landscape: forest_age:`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @param releases data.table. From [vri_releases()].
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_forest_age_vri <- function(rows, acfg, web_cue, releases) {
  if (is.null(releases) || !nrow(releases)) {
    stop(
      'landscape: forest_age: source: vri needs VRI releases (landscape: species: vri: releases:)',
      call. = FALSE
    )
  }
  fb <- acfg$vri$fallback
  if (!is.null(fb) && is.null(acfg[[fb]])) {
    stop(
      'landscape: forest_age: vri: fallback: ',
      fb,
      ' has no settings (landscape: forest_age: ',
      fb,
      ':)',
      call. = FALSE
    )
  }
  grids <- as.call(c(quote(list), purrr::map(paste0('vri_grid_', releases$year), as.symbol)))
  out <- list()
  if (!is.null(fb)) {
    out <- list(
      tar_target_raw(
        'cfg_forest_age_map',
        substitute(cfg$landscape$forest_age[[FB]], list(FB = fb))
      ),
      tar_target_raw(
        'forest_age_map_years',
        substitute(
          age_maps_used(unlist(cfg_forest_age_map$years), FY, LY),
          list(FB = fb, FY = year_bound(rows$first_year, 1), LY = year_bound(rows$last_year, 2))
        )
      ),
      tar_target_raw(
        'forest_age_map_file',
        quote(fill_year(cfg_forest_age_map$url, forest_age_map_years)),
        pattern = quote(map(forest_age_map_years)),
        format = 'url',
        cue = web_cue
      ),
      tar_target_raw(
        'forest_age_maps',
        substitute(
          prep_forest_age_map(
            forest_age_map_file,
            templates,
            file.path(
              landscape_dir,
              'forest_age',
              FB,
              paste0('map_', forest_age_map_years, '.tif')
            ),
            cfg_forest_age_map$archive_file,
            isTRUE(cfg_forest_age_map$zero_is_na),
            cfg_access$access,
            cfg_access$cache
          ),
          list(FB = fb)
        ),
        pattern = quote(map(forest_age_map_file, forest_age_map_years)),
        format = 'file'
      )
    )
  }
  out <- c(
    out,
    list(
      tar_target_raw('forest_age_years', years_call(rows)),
      tar_target_raw(
        'forest_age_files',
        substitute(
          build_forest_age_vri_year(
            GRIDS,
            ASOF,
            forest_age_years,
            disturb_events,
            fallback_maps = FBMAPS,
            fallback_years = FBYEARS,
            regrowth = cfg_regrowth,
            resolutions = RES,
            templates = templates,
            out_dir = file.path(landscape_dir, 'forest_age', 'vri'),
            margin = template_margin
          ),
          list(
            GRIDS = grids,
            ASOF = releases$asof,
            FBMAPS = if (is.null(fb)) NULL else quote(forest_age_maps),
            FBYEARS = if (is.null(fb)) NULL else quote(forest_age_map_years),
            RES = sort(unique(rows$resolution))
          )
        ),
        pattern = quote(map(forest_age_years)),
        format = 'file'
      )
    )
  )
  c(out, pick_targets(rows, 'forest_age_files', function(i) 'forest_age'))
}
#' @title Targets: CanLaBS maps on the finest template
#' @description The settings (`cfg_fire_severity`) and the two CanLaBS rasters (dNBR and
#'   fire year), each tracked by its web address and put onto the finest template
#'   (`fire_severity_maps`). Made for the severity layers and for leaving unburned cells
#'   out of the fire history (`landscape: fire: unburned_dnbr`).
#' @param needed logical. Make them.
#' @param scfg named list. `landscape: fire_severity:`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_fire_severity_maps <- function(needed, scfg, web_cue = tar_cue()) {
  if (!needed) {
    return(list())
  }
  list(
    tar_target(cfg_fire_severity, cfg$landscape$fire_severity),
    source_target('fire_severity_dnbr_file', scfg$dnbr, quote(cfg_fire_severity$dnbr), web_cue),
    source_target(
      'fire_severity_year_file',
      scfg$fire_year,
      quote(cfg_fire_severity$fire_year),
      web_cue
    ),
    tar_target(
      fire_severity_maps,
      c(
        prep_fire_severity_map(
          fire_severity_dnbr_file,
          templates,
          file.path(landscape_dir, 'fire_severity', 'canlabs_dnbr.tif'),
          cfg_access$access,
          cfg_access$cache
        ),
        prep_fire_severity_map(
          fire_severity_year_file,
          templates,
          file.path(landscape_dir, 'fire_severity', 'canlabs_fire_year.tif'),
          cfg_access$access,
          cfg_access$cache
        )
      ),
      format = 'file'
    )
  )
}
#' @title Targets: fires with no outline that CanLaD and NTEMS agree on
#' @description With `landscape: fire: no_outline:`: CanLaD's annual maps for its years
#'   (`canlad: first_year`, `last_year`; each tracked by its web address), their cells of
#'   `canlad: code` (wildfire), NTEMS's fire cells, the cells both record within
#'   `within_years` with no outline of those years (see [no_outline_fire_cells()]), and
#'   `fire_history` with them added.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_fire_no_outline <- function(web_cue = tar_cue()) {
  list(
    tar_target(cfg_fire_canlad, reading_settings(cfg$landscape$fire$no_outline$canlad)),
    tar_target(cfg_fire_ntems, reading_settings(cfg$landscape$fire$no_outline$ntems)),
    tar_target(cfg_fire_no_outline_within, cfg$landscape$fire$no_outline$within_years %||% 1L),
    tar_target(
      fire_canlad_years,
      seq(cfg_fire_canlad$first_year, cfg_fire_canlad$last_year)
    ),
    tar_target(
      fire_canlad_file,
      fill_year(cfg_fire_canlad$url, fire_canlad_years),
      pattern = map(fire_canlad_years),
      format = 'url',
      cue = web_cue
    ),
    tar_target(
      fire_canlad_parts,
      canlad_annual_harvest(
        fire_canlad_file,
        fire_canlad_years,
        template_margin,
        cfg_fire_canlad$code %||% 1L,
        cfg_access$access,
        cfg_access$cache
      ),
      pattern = map(fire_canlad_file, fire_canlad_years),
      iteration = 'list'
    ),
    tar_target(
      fire_ntems,
      ntems_fire_cells(
        cfg_fire_ntems$url,
        template_margin,
        cfg_fire_ntems$target_file,
        cfg_fire_ntems$first_year %||% 1985L,
        cfg_fire_ntems$last_year %||% 2022L,
        cfg_access$access,
        cfg_access$cache
      )
    ),
    tar_target(
      fire_no_outline,
      no_outline_fire_cells(
        fire_ntems,
        data.table::rbindlist(fire_canlad_parts),
        fire_polygons,
        template_margin,
        cfg_fire_no_outline_within
      )
    ),
    tar_target(
      fire_history,
      unique(data.table::rbindlist(c(fire_history_parts, list(fire_no_outline))))
    )
  )
}
#' @title Targets: yearly fire severity
#' @description With severity rows in the layer table (`severity_dnbr`,
#'   `severity_high`, `severity_moderate`, `severity_unknown`, `severity_before`; `class` = years counted as recent,
#'   blank for any fire): with the CanLaBS maps of [targets_fire_severity_maps()],
#'   for each window one target per year building every metric and
#'   resolution asked for (see [build_fire_severity_year()]), and one
#'   `layer_files_<name>` per row. Uses the fire history (`fire_history`).
#' @param built data.table. The layer-table rows with a `build`.
#' @param scfg named list. `landscape: fire_severity:`.
#' @param web_cue tar_cue for the web sources (see `run: check_web_files`).
#' @return list of targets.
#' @keywords internal
#' @noRd
targets_fire_severity <- function(built, scfg, web_cue = tar_cue()) {
  rows <- built[startsWith(build, 'severity_')]
  if (nrow(rows) == 0) {
    return(list())
  }
  rows[, window := as.integer(class)]
  out <- list()
  rows[, key := fifelse(is.na(window), 'fire_severity', paste0('fire_severity_w', window))]
  for (k in unique(rows$key)) {
    kr <- rows[key == k]
    win <- kr$window[1]
    files_nm <- paste0(k, '_files')
    years_nm <- paste0(k, '_years')
    out <- c(
      out,
      list(
        tar_target_raw(years_nm, years_call(kr)),
        tar_target_raw(
          files_nm,
          substitute(
            build_fire_severity_year(
              fire_history,
              fire_severity_maps[1],
              fire_severity_maps[2],
              METRICS,
              RES,
              YEARS,
              WIN,
              templates,
              file.path(landscape_dir, 'fire_severity'),
              PREFIX,
              high = cfg_fire_severity$high,
              moderate = cfg_fire_severity$moderate,
              margin = template_margin,
              first_year = cfg_fire_severity$first_year
            ),
            list(
              METRICS = sort(unique(sub('^severity_', '', kr$build))),
              RES = sort(unique(kr$resolution)),
              YEARS = as.symbol(years_nm),
              WIN = if (is.na(win)) Inf else win,
              PREFIX = k
            )
          ),
          pattern = substitute(map(YEARS), list(YEARS = as.symbol(years_nm))),
          format = 'file'
        )
      )
    )
    out <- c(
      out,
      pick_targets(kr, files_nm, function(i) paste0(k, '_', sub('^severity_', '', kr$build[i])))
    )
  }
  out
}
#' @title A source's settings without its matching rules
#' @description Drops the settings that only say how records are matched (`within_years`,
#'   `years_after`, `alone`), so a target reading the source does not rerun when they change.
#'   Exported because target commands call it when they run.
#' @param x named list. One source's settings (e.g. `landscape: fire: no_outline: ntems:`).
#' @return named list.
#' @export
reading_settings <- function(x) {
  x[setdiff(names(x), c('within_years', 'years_after', 'alone'))]
}
#' @title A target tracking one source raster, given by path or url
#' @description A local `path` is tracked as a file (format "file"); otherwise
#'   the `url` is tracked by its web address (format "url").
#' @param name character. Target name.
#' @param src named list. The source's settings (`url` or `path`).
#' @param expr call. Where the target reads the source's settings, e.g.
#'   `quote(cfg_fire_severity$dnbr)`.
#' @param web_cue tar_cue for web sources.
#' @return a target.
#' @keywords internal
#' @noRd
source_target <- function(name, src, expr, web_cue = tar_cue()) {
  if (nzchar(src$path %||% '')) {
    tar_target_raw(name, substitute(E$path, list(E = expr)), format = 'file')
  } else {
    tar_target_raw(name, substitute(E$url, list(E = expr)), format = 'url', cue = web_cue)
  }
}
#' @title One layer_files_<name> target per row, picking its files from a builder
#' @param rows data.table. Layer-table rows.
#' @param files_nm character. Name of the builder's files target.
#' @param prefix function(i) giving row i's file name prefix.
#' @param fill logical. Years without their own file use the latest earlier one.
#' @return list of targets.
#' @keywords internal
#' @noRd
pick_targets <- function(rows, files_nm, prefix, fill = FALSE) {
  purrr::map(seq_len(nrow(rows)), function(i) {
    yearly <- isTRUE(rows$yearly[i])
    tar_target_raw(
      paste0('layer_files_', rows$name[i]),
      substitute(
        pick_layer_files(FILES, PREFIX, RES, FY, LY, FILL),
        list(
          FILES = as.symbol(files_nm),
          PREFIX = prefix(i),
          RES = rows$resolution[i],
          FY = if (yearly) year_bound(rows$first_year[i], 1) else NA,
          LY = if (yearly) year_bound(rows$last_year[i], 2) else NA,
          FILL = fill
        )
      ),
      format = 'file'
    )
  })
}

#' @title First or last year of some layer-table rows, for a target's command
#' @description The earliest `first_year` (or latest `last_year`) as a number
#'   when all rows give one; otherwise a call that fills blanks from the
#'   `layer_years` target.
#' @param x integer. The rows' first_year (or last_year).
#' @param which 1 for first (earliest), 2 for last (latest).
#' @return integer, or a call.
#' @keywords internal
#' @noRd
year_bound <- function(x, which) {
  x <- as.integer(x)
  if (length(x) && !anyNA(x)) {
    return(if (which == 1) min(x) else max(x))
  }
  substitute(
    FUN(fill_years(X, layer_years[I])),
    list(FUN = as.name(if (which == 1) 'min' else 'max'), X = x, I = which)
  )
}

#' @title The years some layer-table rows are built for, for a target's command
#' @param rows data.table. Layer-table rows.
#' @return call: `seq(first, last)`.
#' @keywords internal
#' @noRd
years_call <- function(rows) {
  substitute(seq(A, B), list(A = year_bound(rows$first_year, 1), B = year_bound(rows$last_year, 2)))
}
