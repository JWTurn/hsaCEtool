# === Project settings ------------------------------------------------------
# Reading, combining and checking the settings in config/

#' @title Read a project's settings
#' @description Combines the package's default settings (`inst/config/default.yaml`),
#'   `config/<project>.yaml`,
#'   `config/local.yaml` (settings for this computer only, e.g. folder paths) and
#'   the optional `config/<project>.R`, in that order, later ones winning.
#'   Files in `shared` (e.g. settings several pipelines of one study share) come
#'   between the package's defaults and the project file.
#'   Inputs named in the package's inputs table (`inst/extdata/inputs_default.csv`)
#'   and the project's (`inputs: inputs_<project>.csv`, read with
#'   [read_inputs_table()]) are put where the settings name them (`input: <name>`).
#'   If
#'   `locations: sources:` names a CSV file (e.g. `locations_NMC.csv`), the sources
#'   are read from it with [read_location_sources()], and if `locations: cleaning:
#'   params: exclude_points:` names one, the points are read with
#'   [read_exclude_points()], and each disturbance source with a `crosswalk:`
#'   gets its categories from that table ([apply_disturbance_crosswalk()]) (all
#'   before `<project>.R`). The
#'   result is checked with [check_config()].
#' @param project character. Project name, matching `config/<project>.yaml` (e.g. "NMC").
#' @param config_dir character. Folder holding the project's settings files.
#' @param defaults character. The default settings file; normally the one in this package.
#' @param shared character or NULL. Settings files read after `defaults` and
#'   before the project file, in order, later ones winning. NULL (the default)
#'   = none.
#' @param project_file character or NULL. The project's settings file, if not
#'   `<config_dir>/<project>.yaml` (e.g. a pipeline's `default.yaml`). NULL (the
#'   default) = `<config_dir>/<project>.yaml`.
#' @return Named list of settings.
#' @author Julie W. Turner
#' @export
read_config <- function(
  project,
  config_dir = 'config',
  defaults = system.file('config', 'default.yaml', package = 'hsaCEtool'),
  shared = NULL,
  project_file = NULL
) {
  if (!nzchar(project)) {
    stop('No project chosen. Set one first, e.g. Sys.setenv(TAR_PROJECT = "NMC")')
  }
  project_file <- project_file %||% file.path(config_dir, paste0(project, '.yaml'))
  local_file <- file.path(config_dir, 'local.yaml')
  override_file <- file.path(config_dir, paste0(project, '.R'))
  if (!file.exists(project_file)) {
    stop('No settings file for project "', project, '": expected ', project_file)
  }

  # a default.yaml in config_dir is fine if it is read as shared or project settings
  dflt <- file.path(config_dir, 'default.yaml')
  used <- normalizePath(c(project_file, shared), mustWork = FALSE)
  if (file.exists(dflt) && !normalizePath(dflt) %in% used) {
    warning(
      file.path(config_dir, 'default.yaml'),
      ' is not read: the defaults come from the hsaCEtool package. ',
      'Put settings that differ in ',
      project_file,
      call. = FALSE
    )
  }
  cfg <- read_settings_file(defaults)
  for (f in shared) {
    if (!file.exists(f)) {
      stop('Shared settings file not found: ', f, call. = FALSE)
    }
    cfg <- merge_config(cfg, read_settings_file(f))
  }
  cfg <- merge_config(cfg, read_settings_file(project_file))
  if (file.exists(local_file)) {
    cfg <- merge_config(cfg, read_settings_file(local_file))
  }
  # inputs named in a table: the package's (national inputs) and the project's
  inputs <- read_inputs_table(system.file('extdata', 'inputs_default.csv', package = 'hsaCEtool'))
  in_file <- cfg$inputs %||% ''
  if (is.character(in_file) && length(in_file) == 1 && nzchar(in_file)) {
    inputs <- merge_inputs_tables(inputs, read_inputs_table(file.path(config_dir, in_file)))
  }
  cfg <- apply_inputs_table(cfg, inputs)
  # sources given as a table: turned into the same settings as typed in the YAML
  src_file <- cfg$locations$sources
  if (is.character(src_file) && length(src_file) == 1) {
    cfg <- apply_location_sources(cfg, read_location_sources(file.path(config_dir, src_file)))
  }
  pts_file <- cfg$locations$cleaning$params$exclude_points
  if (is.character(pts_file) && length(pts_file) == 1) {
    cfg$locations$cleaning$params$exclude_points <- read_exclude_points(file.path(
      config_dir,
      pts_file
    ))
  }
  if (length(cfg$landscape$disturbance$sources)) {
    cfg$landscape$disturbance <- apply_disturbance_crosswalks(cfg$landscape$disturbance, config_dir)
    cfg$landscape$disturbance <- expand_yearly_files(cfg$landscape$disturbance)
  }
  if (file.exists(override_file)) {
    override <- source(override_file, local = new.env())$value
    if (!is.function(override)) {
      stop(override_file, ' must end with a function(cfg) that returns the changed settings')
    }
    cfg <- override(cfg)
  }

  if (nzchar(cfg$landscape$layers %||% '')) {
    cfg$layers <- read_layers(file.path(config_dir, cfg$landscape$layers))
  }
  # seasons: the project's season table, or the package's
  season_file <- cfg$model$season_table %||% ''
  season_file <- if (nzchar(season_file)) {
    file.path(config_dir, season_file)
  } else {
    system.file('extdata', 'seasons_default.csv', package = 'hsaCEtool')
  }
  cfg$seasons <- read_seasons(season_file)
  cfg$project$name <- project
  cfg$config_dir <- config_dir
  check_config(cfg)
  cfg
}

#' @title Read one YAML settings file
#' @description Like `yaml::read_yaml()`, but a bare `y` or `n` stays text
#'   rather than becoming TRUE/FALSE, so `columns: {x: lon, y: lat}` works, and
#'   whole numbers too large for R's integers (e.g. Movebank study IDs) are kept
#'   as numbers rather than becoming NA.
#' @param file character. Path to a .yaml file.
#' @return named list.
#' @keywords internal
#' @noRd
read_settings_file <- function(file) {
  yaml::read_yaml(
    file,
    handlers = list(
      'bool#yes' = function(x) if (x %in% c('y', 'Y')) x else TRUE,
      'bool#no' = function(x) if (x %in% c('n', 'N')) x else FALSE,
      'int' = function(x) {
        i <- suppressWarnings(as.integer(x))
        if (is.na(i)) as.numeric(x) else i
      }
    )
  )
}

#' @title Resolutions with a moving window
#' @description The resolutions in a `window_m:` setting whose radius is set and
#'   above 0. A resolution set to null (`~`) or 0 has no window, so a project can
#'   turn off a window in the defaults (e.g. `window_m: {'90': 450, '240': ~}`).
#' @param window_m named list. Moving-window radius (m) by resolution.
#' @return Character vector of resolutions.
#' @keywords internal
#' @noRd
window_resolutions <- function(window_m) {
  names(Filter(function(w) !is.null(w) && w > 0, window_m))
}

#' @title Combine two sets of settings
#' @description Settings in `y` replace those in `x`. Named sections (e.g.
#'   `tracks:`) are combined setting by setting; lists and single values are
#'   replaced whole, so a project can shorten a list such as `cleaning: steps:`.
#' @param x,y named lists of settings.
#' @return Named list.
#' @keywords internal
#' @noRd
merge_config <- function(x, y) {
  is_section <- function(l) {
    is.list(l) && length(l) > 0 && !is.null(names(l)) && all(nzchar(names(l)))
  }
  for (nm in names(y)) {
    if (is_section(x[[nm]]) && is_section(y[[nm]])) {
      x[[nm]] <- merge_config(x[[nm]], y[[nm]])
    } else {
      x[nm] <- list(y[[nm]])
    }
  }
  x
}

#' @title Check a project's settings
#' @description Stops with a plain-language message for the problems that would
#'   otherwise only show up part way through a run.
#' @param cfg named list of settings from [read_config()].
#' @return `cfg`, invisibly.
#' @author Julie W. Turner
#' @export
check_config <- function(cfg) {
  problems <- character()
  add <- function(...) problems <<- c(problems, paste0(...))

  # projection must exist and be in metres
  crs <- sf::st_crs(cfg$project$crs)
  if (is.na(crs)) {
    add('project: crs "', cfg$project$crs, '" is not a known coordinate system')
  } else if (!identical(crs$units_gdal, 'metre')) {
    add('project: crs must have units in metres (step lengths and buffers are in metres)')
  }

  # location sources
  premade <- cfg$locations$premade
  if (!is.null(premade) && is.null(premade$path) && is.null(premade$url)) {
    add('locations: premade: give a path or a url')
  }
  if (isTRUE(cfg$locations$premade_write) && !is.null(premade)) {
    add(
      'locations: premade_write: true is for the phase that cleans the locations; ',
      'this one reads premade files (premade:)'
    )
  }
  if (isTRUE(cfg$locations$premade_upload)) {
    if (!isTRUE(cfg$locations$premade_write)) {
      add('locations: premade_upload: true needs premade_write: true')
    }
    if (!length(cfg$locations$premade_folder)) {
      add('locations: premade_upload: true needs premade_folder: (the Drive folder(s))')
    }
  }
  if (length(cfg$locations$sources) == 0 && is.null(premade)) {
    add('locations: sources is empty, so there are no caribou locations to read')
  }
  for (i in seq_along(cfg$locations$sources)) {
    src <- cfg$locations$sources[[i]]
    type <- src$type %||% 'file'
    if (!type %in% c('file', 'movebank', 'bc')) {
      add('locations: sources ', i, ': type must be "file", "movebank" or "bc", not "', type, '"')
    }
    if (type == 'bc' && is.null(src$new$path) && is.null(src$new$url)) {
      add('locations: sources ', i, ': a bc source needs `new:` with a path or a url')
    }
    if (type == 'file' && is.null(src$path) && is.null(src$url)) {
      add('locations: sources ', i, ': give a path or a url')
    }
    if (type == 'movebank' && is.null(src$study)) {
      add('locations: sources ', i, ': a movebank source needs a study')
    }
  }
  # each source's targets are named after it (see source_target_name())
  src_nms <- purrr::imap_chr(cfg$locations$sources, function(src, i) source_target_name(src, i))
  dup <- unique(src_nms[duplicated(src_nms)])
  if (length(dup)) {
    add(
      'locations: sources: two sources have the same name (after replacing characters other than ',
      'letters, digits and _): ',
      paste(sub('locations_source_', '', dup, fixed = TRUE), collapse = ', ')
    )
  }

  # cleaning steps must exist
  for (step in unlist(cfg$locations$cleaning$steps)) {
    if (
      is.null(cfg$locations$cleaning$custom[[step]]) &&
        !exists(paste0('clean_', step), mode = 'function')
    ) {
      add('locations: cleaning: unknown step "', step, '"')
    }
  }
  steps <- unlist(cfg$locations$cleaning$steps)
  if ('captures' %in% steps && is.null(cfg$locations$captures)) {
    add('locations: cleaning step captures needs locations: captures (a capture log)')
  }
  if ('mortality_records' %in% steps && length(cfg$locations$mortality_records) == 0) {
    add('locations: cleaning step mortality_records needs locations: mortality_records')
  }

  sa_add <- cfg$locations$study_area$add
  if (!is.null(sa_add)) {
    if (sum(!is.null(sa_add$path), !is.null(sa_add$url), !is.null(sa_add[['target']])) != 1) {
      add('locations: study_area: add: give one of a path, a url or a target')
    } else if (
      !is.null(sa_add[['target']]) &&
        !(is.character(sa_add[['target']]) &&
          length(sa_add[['target']]) == 1 &&
          make.names(sa_add[['target']]) == sa_add[['target']])
    ) {
      add('locations: study_area: add: target must be the name of one target')
    }
    if (!is.null(cfg$locations$study_area$source)) {
      add(
        'locations: study_area: add: is used only when the study area is built from the fixes, ',
        'not with study_area: source:'
      )
    }
  }

  if (!cfg$locations$crop_method %in% c('bbox', 'within')) {
    add('locations: crop_method must be "bbox" or "within"')
  }
  if (
    length(cfg$tracks$min_year) &&
      length(cfg$tracks$max_year) &&
      cfg$tracks$min_year > cfg$tracks$max_year
  ) {
    add('tracks: min_year is after max_year')
  }
  if (!cfg$landscape$access %in% c('stream', 'download')) {
    add('landscape: access must be "stream" or "download"')
  }
  if (!is.null(cfg$layers)) {
    builds <- c(
      'harvest_year',
      'harvest_pa',
      'harvest_dens',
      'harvest_dist',
      'landcover',
      'landcover_cell',
      'disturb_dist',
      'disturb_pa',
      'disturb_dens',
      'elevation',
      'northness',
      'fire_year',
      'fire_pa',
      'fire_dens',
      'fire_dist',
      'forest_age',
      'severity_dnbr',
      'severity_high',
      'severity_moderate',
      'severity_unknown',
      'severity_before',
      'species_share',
      'species_share_cell',
      'species_crown',
      'species_crown_cell',
      'harvest_class',
      'harvest_class_cell',
      'harvest_class_age',
      'harvest_class_age_cell',
      'stand_share',
      'stand_share_cell'
    )
    built <- cfg$layers[!is.na(build)]
    bad <- built[!build %in% builds]$name
    if (length(bad)) {
      add(
        'layer table: unknown build for ',
        paste(bad, collapse = ', '),
        ' (available: ',
        paste(builds, collapse = ', '),
        ')'
      )
    }
    res_ok <- cfg$landscape$template$base_res * unlist(cfg$landscape$template$factors)
    bad <- built[!resolution %in% res_ok]$name
    if (length(bad)) {
      add(
        'layer table: built layers need a resolution of ',
        paste(res_ok, collapse = ', '),
        ' m (landscape: template: base_res x factors): ',
        paste(bad, collapse = ', ')
      )
    }
    # builders that average their coarser layers from their finest one need each
    # coarser resolution to be a whole multiple of it (e.g. 90 m species cells
    # cannot make 1200 m cells: 13.3 across); otherwise the build fails late
    groups <- list(
      species = startsWith(built$build, 'species_') | startsWith(built$build, 'harvest_class'),
      landcover = built$build %in% c('landcover', 'landcover_cell'),
      forest_age = built$build %in% 'forest_age'
    )
    for (g in names(groups)) {
      res <- sort(unique(as.numeric(built$resolution[groups[[g]]])))
      bad <- res[abs(res / res[1] - round(res / res[1])) > 1e-9]
      if (length(bad)) {
        add(
          'layer table: ',
          g,
          ' layers at ',
          paste(bad, collapse = ', '),
          ' m are not whole multiples of the finest ',
          g,
          ' layer (',
          res[1],
          ' m), which they are averaged from'
        )
      }
    }
    # year of harvest or fire: each coarser resolution is averaged from the one
    # before (year_from: previous) or from the finest (finest); distances are
    # averaged from the finest of each layer's rows
    nests <- function(res, from) {
      res <- sort(unique(as.numeric(res)))
      ref <- if (from == 'finest') rep(res[1], length(res) - 1) else head(res, -1)
      res[-1][abs(res[-1] / ref - round(res[-1] / ref)) > 1e-9]
    }
    for (fam in c('harvest', 'fire')) {
      from <- cfg$landscape[[fam]]$year_from %||% 'previous'
      if (!from %in% c('previous', 'finest')) {
        add('landscape: ', fam, ': year_from must be "previous" or "finest"')
        next
      }
      bad <- nests(built[build == paste0(fam, '_year')]$resolution, from)
      if (length(bad)) {
        add(
          'layer table: ',
          fam,
          '_year layers at ',
          paste(bad, collapse = ', '),
          ' m are not whole multiples of the ',
          if (from == 'finest') 'finest' else 'next finer',
          ' ',
          fam,
          '_year layer, which they are averaged from (landscape: ',
          fam,
          ': year_from: ',
          from,
          if (from == 'previous') '; "finest" needs only multiples of the finest' else '',
          ')'
        )
      }
    }
    dist <- built[build %in% c('harvest_dist', 'fire_dist', 'disturb_dist')]
    for (k in unique(paste(dist$build, dist$class))) {
      bad <- nests(dist[paste(build, class) == k]$resolution, 'finest')
      if (length(bad)) {
        add(
          'layer table: ',
          sub(' NA$', '', k),
          ' layers at ',
          paste(bad, collapse = ', '),
          ' m are not whole multiples of the finest of them, which they are averaged from'
        )
      }
    }
    lc <- built[build %in% c('landcover', 'landcover_cell')]
    if (nrow(lc)) {
      lcs <- cfg$landscape$landcover
      src <- lcs[[lcs$source %||% '']]
      if (is.null(src)) {
        add(
          'landscape: landcover: source "',
          lcs$source,
          '" has no settings (e.g. scanfi or ntems)'
        )
      } else {
        bad <- lc[!class %in% unlist(src$classes)]$name
        if (length(bad)) {
          add(
            'layer table: class not in landscape: landcover: ',
            lcs$source,
            ': classes: ',
            paste(bad, collapse = ', ')
          )
        }
        fy <- fill_years(lc$first_year, cfg$tracks$min_year %||% NA)
        ly <- fill_years(lc$last_year, cfg$tracks$max_year %||% NA)
        bad <- lc$name[(!is.na(fy) & fy < src$first_year) | (!is.na(ly) & ly > src$last_year)]
        if (length(bad)) {
          add(
            'layer table: ',
            lcs$source,
            ' land cover covers ',
            src$first_year,
            '-',
            src$last_year,
            ' only: ',
            paste(bad, collapse = ', ')
          )
        }
      }
      bad <- setdiff(window_resolutions(lcs$window_m), as.character(res_ok))
      if (length(bad)) {
        add(
          'landscape: landcover: window_m has resolutions without a template: ',
          paste(bad, collapse = ', ')
        )
      }
    }
    if (any(built$build %in% c('elevation', 'northness'))) {
      tc <- cfg$landscape$terrain
      if (!identical(tc$source, 'mrdem') && !is.list(tc$source)) {
        add('landscape: terrain: source must be mrdem or a source (path or url)')
      }
      if (!tc$northness %in% c('fine', 'coarse')) {
        add('landscape: terrain: northness must be "fine" or "coarse"')
      }
      if (!tc$access %in% c('stream', 'download')) {
        add('landscape: terrain: access must be "stream" or "download"')
      }
    }
    fr <- built[startsWith(build, 'fire_')]
    if (nrow(fr)) {
      fc <- cfg$landscape$fire
      if (!nzchar(fc$nbac$url %||% '')) {
        add('landscape: fire: nbac needs a url')
      }
      ly <- fill_years(fr$last_year, cfg$tracks$max_year %||% NA)
      bad <- fr$name[!is.na(ly) & ly > fc$last_year]
      if (length(bad)) {
        add(
          'layer table: fire layers go to ',
          fc$last_year,
          ' only (landscape: fire: last_year): ',
          paste(bad, collapse = ', ')
        )
      }
      bad <- fr[build == 'fire_year' & !is.na(class)]$name
      if (length(bad)) {
        add('layer table: fire_year layers take no class: ', paste(bad, collapse = ', '))
      }
    }
    sr <- built[startsWith(build, 'severity_')]
    if (nrow(sr)) {
      sc <- cfg$landscape$fire_severity
      for (k in c('dnbr', 'fire_year')) {
        if (!nzchar(sc[[k]]$url %||% '') && !nzchar(sc[[k]]$path %||% '')) {
          add('landscape: fire_severity: ', k, ' needs a url or a path (CanLaBS)')
        }
      }
      if (!is.numeric(sc$first_year) || length(sc$first_year) != 1) {
        add('landscape: fire_severity: first_year must be a year (e.g. 1985)')
      }
      if (!is.numeric(sc$high) || !is.numeric(sc$moderate) || sc$moderate >= sc$high) {
        add('landscape: fire_severity: moderate and high must be numbers, moderate below high')
      }
      if (!nzchar(cfg$landscape$fire$nbac$url %||% '')) {
        add('layer table: fire severity layers need landscape: fire: nbac (the fire history)')
      }
      ly <- fill_years(sr$last_year, cfg$tracks$max_year %||% NA)
      bad <- sr$name[!is.na(ly) & ly > (sc$last_year %||% Inf)]
      if (length(bad)) {
        add(
          'layer table: fire severity layers go to ',
          sc$last_year,
          ' only (landscape: fire_severity: last_year): ',
          paste(bad, collapse = ', ')
        )
      }
    }
    ar <- built[build == 'forest_age']
    if (nrow(ar)) {
      ac <- cfg$landscape$forest_age
      # source: vri reads the species VRI releases, with an optional map source as fallback
      vri <- identical(ac$source, 'vri')
      if (vri && !length(cfg$landscape$species$vri$releases)) {
        add('landscape: forest_age: source: vri needs landscape: species: vri: releases')
      }
      maps <- if (vri) ac$vri$fallback else ac$source %||% ''
      for (m in maps) {
        src <- ac[[m]]
        if (is.null(src)) {
          add('landscape: forest_age: "', m, '" has no settings (scanfi or ntems)')
        } else if (length(src$years) == 0 || !nzchar(src$url %||% '')) {
          add('landscape: forest_age: ', m, ' needs a url and years')
        }
      }
      if (isTRUE(ac$reset_by_disturbance) && !nzchar(cfg$landscape$fire$nbac$url %||% '')) {
        add('landscape: forest_age: reset_by_disturbance needs landscape: fire: nbac')
      }
    }
    sr <- cfg$landscape$events$stand_replacing
    if (!is.null(sr)) {
      p <- 'landscape: events: stand_replacing: '
      cf <- sr$check_from %||% 1950L
      lf <- sr$landsat_from %||% 1985L
      if (!is.numeric(cf) || !is.numeric(lf) || cf > lf) {
        add(p, 'check_from and landsat_from must be years, check_from not after landsat_from')
      } else if (cf < lf && is.null(sr$precanlad)) {
        add(p, 'precanlad is needed to check fires from check_from to landsat_from')
      }
      if (is.null(sr$canlad) && is.null(sr$ntems)) {
        add(p, 'needs canlad, ntems or both (to check fires from landsat_from)')
      }
      if (
        !is.null(sr$precanlad) &&
          !all(nzchar(c(sr$precanlad$type_url %||% '', sr$precanlad$year_url %||% '')))
      ) {
        add(p, 'precanlad needs type_input and year_input (or type_url and year_url)')
      }
      for (k in c('canlad', 'ntems')) {
        s <- sr[[k]]
        if (
          !is.null(s) &&
            (!nzchar(s$url %||% '') || !is.numeric(s$first_year) || !is.numeric(s$last_year))
        ) {
          add(p, k, ' needs an input (or url), first_year and last_year')
        }
      }
      if (isTRUE(sr$no_outline) && is.null(cfg$landscape$fire$no_outline)) {
        add(p, 'no_outline: true needs landscape: fire: no_outline')
      }
    }
    hcr <- built[startsWith(build, 'harvest_class')]
    if (nrow(hcr)) {
      if (!any(startsWith(built$build, 'species_'))) {
        add(
          'layer table: harvest_class layers are built with the species layers; add a species row'
        )
      }
      bad <- hcr[!class %in% c('regen', 'regrown', 'regen_last', 'regrown_last')]$name
      if (length(bad)) {
        add(
          'layer table: harvest_class layers need class regen, regrown, regen_last or regrown_last: ',
          paste(bad, collapse = ', ')
        )
      }
    }
    spr <- built[startsWith(build, 'species_')]
    if (nrow(spr)) {
      sc <- cfg$landscape$species
      if (!identical(sc$source, 'vri')) {
        add('layer table: species layers need landscape: species: source: vri')
      }
      if (!nzchar(sc$crosswalk %||% '')) {
        add('layer table: species layers need landscape: species: crosswalk')
      }
      if (!length(sc$vri$releases)) {
        add('layer table: species layers need landscape: species: vri: releases')
      }
      bad <- spr[is.na(class) | !nzchar(class)]$name
      if (length(bad)) {
        add(
          'layer table: species layers need a class (model species): ',
          paste(bad, collapse = ', ')
        )
      }
      bad <- setdiff(window_resolutions(sc$window_m), as.character(res_ok))
      if (length(bad)) {
        add(
          'landscape: species: window_m has resolutions without a template: ',
          paste(bad, collapse = ', ')
        )
      }
      if (!nzchar(cfg$landscape$fire$nbac$url %||% '')) {
        add('layer table: species layers need landscape: fire: nbac')
      }
      msg <- tryCatch(
        {
          regrowth_years(cfg$landscape$regrowth)
          NULL
        },
        error = conditionMessage
      )
      if (!is.null(msg)) {
        add(msg)
      }
    }
    dr <- built[startsWith(build, 'disturb_')]
    if (nrow(dr)) {
      dcfg <- cfg$landscape$disturbance
      if (length(dcfg$sources) == 0) {
        add('layer table: disturbance layers need landscape: disturbance: sources')
      }
      cats <- character()
      for (nm in names(dcfg$sources)) {
        src <- dcfg$sources[[nm]]
        if (!nzchar(src$url %||% '') && !nzchar(src$path %||% '') && is.null(src$from)) {
          add('landscape: disturbance: sources: ', nm, ' needs a url or path')
        }
        for (f in src$files) {
          if (is.null(f$file)) {
            add('landscape: disturbance: sources: ', nm, ': each of files needs a file')
          }
          if (is.null(f$category) && length(f$rules) == 0) {
            add('landscape: disturbance: sources: ', nm, ': ', f$file, ' needs a category or rules')
          }
          if (!is.null(f$lookup) && is.null(dcfg$lookups[[f$lookup$table %||% '']])) {
            add(
              'landscape: disturbance: sources: ',
              nm,
              ': ',
              f$file,
              ' uses lookup "',
              f$lookup$table,
              '", which is not in landscape: disturbance: lookups'
            )
          }
          cats <- c(
            cats,
            f$category,
            purrr::map_chr(f$rules, function(r) r$category %||% NA_character_)
          )
        }
      }
      bad <- dr[!class %in% setdiff(cats, 'drop')]$name
      if (length(bad)) {
        add(
          'layer table: class not given to any feature by landscape: disturbance: sources: ',
          paste(bad, collapse = ', ')
        )
      }
    }
  }
  if (!cfg$extract$where %in% c('start', 'end', 'both')) {
    add('extract: where must be "start", "end" or "both"')
  }
  # iSSA models (see R/models.R)
  for (p in check_model_settings(cfg$model %||% list(), cfg$tracks$n_random, cfg$seasons)) {
    add(p)
  }

  if (length(problems)) {
    stop(
      'Problems in the settings for project "',
      cfg$project$name,
      '":\n  - ',
      paste(problems, collapse = '\n  - '),
      call. = FALSE
    )
  }
  invisible(cfg)
}
