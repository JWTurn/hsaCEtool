# === Targets: settings and caribou locations -----------------------------------
# Comparable to the caribouLocPrep SpaDES module.

#' @title Targets holding each section of the settings
#' @description Each stage reads its own settings section through one of these
#'   targets, so editing one section only reruns the stages that use it.
#' @param cfg named list of settings from [read_config()].
#' @return list of targets.
#' @author Julie W. Turner
#' @export
targets_config <- function(cfg) {
  list(
    tar_target(cfg_project, cfg$project),
    tar_target(cfg_paths, cfg$paths),
    # only what the readers use, so cleaning or study area edits don't rerun downloads
    tar_target(
      cfg_locations,
      cfg$locations[intersect(
        c('columns', 'input_crs', 'keep_columns', 'tz'),
        names(cfg$locations)
      )]
    ),
    tar_target(cfg_source_duplicates, cfg$locations$source_duplicates),
    tar_target(cfg_cleaning, cfg$locations$cleaning),
    tar_target(cfg_study_area, cfg$locations$study_area),
    tar_target(cfg_crop_method, cfg$locations$crop_method),
    # columns kept after cleaning (with the columns tracks are split by) and how study, herd and juris are made
    tar_target(
      cfg_finish,
      list(
        keep = if (length(cfg$locations$keep_after_cleaning)) {
          unique(c(unlist(cfg$locations$keep_after_cleaning), unlist(cfg$tracks$split_by)))
        },
        study = cfg$locations$study,
        herd = cfg$locations$herd,
        juris = cfg$locations$juris,
        fill = cfg$locations$fill
      )
    ),
    tar_target(cfg_subset, cfg$subset),
    tar_target(cfg_tracks, cfg$tracks),
    tar_target(cfg_template, cfg$landscape$template),
    tar_target(cfg_margin, cfg$landscape$distance_margin_m %||% 0),
    # the harvest source and the BC cutblock settings are left out of cfg_harvest,
    # so projects using CanLaD do not rerun when they are added
    tar_target(
      cfg_harvest,
      cfg$landscape$harvest[setdiff(names(cfg$landscape$harvest), c('source', 'bc_cutblocks'))]
    ),
    tar_target(cfg_harvest_bc, cfg$landscape$harvest$bc_cutblocks),
    tar_target(cfg_landcover, cfg$landscape$landcover),
    tar_target(cfg_terrain, cfg$landscape$terrain),
    tar_target(cfg_fire, cfg$landscape$fire),
    tar_target(cfg_forest_age, cfg$landscape$forest_age),
    tar_target(
      cfg_access,
      list(
        access = cfg$landscape$access,
        cache = if (nzchar(cfg$paths$input_cache %||% '')) {
          cfg$paths$input_cache
        } else {
          cfg$paths$inputs
        }
      )
    ),
    tar_target(cfg_extract, cfg$extract[setdiff(names(cfg$extract), 'availability_by')]),
    tar_target(cfg_availability_by, cfg$extract$availability_by)
  )
}

#' @title Targets: read, clean and crop caribou locations
#' @description One target per data source in `locations: sources:` (a local
#'   file, a URL, a Movebank study, or the B.C. telemetry exports combined by
#'   [read_bc_locations()], with a `_log` target counting each step), then:
#'   combine (flagging fixes an earlier-listed source also has, see
#'   `flag_source_duplicates()`), clean (logging the fixes each step removed,
#'   what happened to fixes flagged as mortalities, see [check_mortality()],
#'   counts of possible mortalities or dropped collars, see [summarize_flags()],
#'   and how each animal's `mortality_status` was decided (`mortality_rules`, see [mortality_status_rules()])),
#'   make the study area, and keep the locations inside it. Fixes with dates
#'   but no times help make the study area but are then dropped
#'   ([drop_date_only()]). `locations` keeps only the columns needed later,
#'   with `sex` coded and `study`, `herd` and `juris` added ([finish_locations()]); `herd_check`
#'   counts animals by source, jurisdiction, study and herd; `fix_intervals`
#'   summarizes the hours between fixes by animal and by each column in
#'   `locations: fix_intervals: by:` ([summarize_fix_intervals()]).
#'
#'   With `locations: premade:` set, a cleaned locations file (saved from
#'   `locations_clean`) is read instead ([read_premade_locations()]) and the
#'   sources are neither read nor cleaned. The study area and extended study
#'   area are each built, or read from their `source:` if one is set.
#' @inheritParams targets_config
#' @return list of targets.
#' @author Julie W. Turner
#' @export
targets_locations <- function(cfg) {
  src_targets <- list()
  src_names <- character()
  premade <- cfg$locations$premade
  # with premade cleaned locations, the sources are not read
  sources <- if (is.null(premade)) cfg$locations$sources else list()
  # freeze_downloads: a download reruns only if its file is missing or changed
  # (or with refresh: true), not when settings, paths or package code change
  freeze <- isTRUE(cfg$locations$freeze_downloads)
  for (i in seq_along(sources)) {
    src <- sources[[i]]
    nm <- source_target_name(src, i)
    cue <- tar_cue(mode = if (isTRUE(src$refresh)) 'always' else 'thorough')
    if (identical(src$type, 'movebank')) {
      src_targets <- c(
        src_targets,
        list(
          # download one at a time, on the main process (Movebank limits parallel
          # requests); depends only on the study, so reading changes don't re-download
          tar_target_raw(
            paste0(nm, '_download'),
            substitute(
              download_movebank(SRC, cfg_paths),
              list(SRC = src[intersect(c('study', 'name'), names(src))])
            ),
            format = 'file',
            cue = download_cue(src$refresh, freeze),
            deployment = 'main'
          ),
          tar_target_raw(
            nm,
            substitute(
              read_movebank(FILE, SRC, cfg_locations, cfg_project$crs),
              list(FILE = as.symbol(paste0(nm, '_download')), SRC = src)
            )
          )
        )
      )
    } else if (identical(src$type, 'bc')) {
      files <- list(NEW = quote(NULL), OLD = quote(NULL), REF = quote(NULL))
      for (part in intersect(c('new', 'old', 'reference'), names(src))) {
        part_nm <- paste0(nm, '_', part)
        part_cue <- download_cue(isTRUE(src$refresh) || isTRUE(src[[part]]$refresh), freeze)
        src_targets <- c(
          src_targets,
          list(
            tar_target_raw(
              part_nm,
              substitute(get_source(SRC, cfg_paths), list(SRC = source_key(src[[part]]))),
              format = 'file',
              cue = part_cue
            )
          )
        )
        files[[c(new = 'NEW', old = 'OLD', reference = 'REF')[[part]]]] <- as.symbol(part_nm)
      }
      src_targets <- c(
        src_targets,
        list(
          tar_target_raw(
            nm,
            substitute(
              read_bc_locations(NEW, OLD, REF, SRC, cfg_locations, cfg_project$crs),
              c(files, list(SRC = src))
            )
          ),
          tar_target_raw(
            paste0(nm, '_log'),
            substitute(attr(X, 'merge_log'), list(X = as.symbol(nm)))
          )
        )
      )
    } else {
      # a path or a url: get (download) the file, then read it, so changes to
      # how it is read don't download it again
      file_nm <- paste0(nm, '_file')
      src_targets <- c(
        src_targets,
        list(
          tar_target_raw(
            file_nm,
            substitute(get_source(SRC, cfg_paths), list(SRC = source_key(src))),
            format = 'file',
            cue = download_cue(src$refresh, freeze)
          ),
          tar_target_raw(
            nm,
            substitute(
              read_locations_file(FILE, SRC, cfg_locations, cfg_project$crs),
              list(FILE = as.symbol(file_nm), SRC = src)
            ),
            cue = cue
          )
        )
      )
    }
    src_names <- c(src_names, nm)
  }

  # records kept outside the location data: a capture log and recorded deaths
  rec_targets <- list()
  cap <- cfg$locations$captures
  if (!is.null(cap) && is.null(premade)) {
    rec_targets <- c(
      rec_targets,
      list(
        tar_target_raw(
          'captures_file',
          substitute(
            get_source(SRC, cfg_paths),
            list(SRC = source_key(utils::modifyList(list(subfolder = 'records'), cap)))
          ),
          format = 'file',
          cue = download_cue(cap$refresh, freeze)
        ),
        tar_target_raw(
          'capture_log',
          substitute(
            read_capture_log(captures_file, COLS, SOURCE, ORDER),
            list(COLS = cap$columns, SOURCE = cap$source, ORDER = cap$date_order %||% 'dmy')
          )
        )
      )
    )
  }
  morts <- cfg$locations$mortality_records
  mort_names <- character()
  for (i in seq_along(if (is.null(premade)) morts)) {
    mr <- morts[[i]]
    nm <- paste0('mortality_records_', i)
    rec_targets <- c(
      rec_targets,
      list(
        tar_target_raw(
          paste0(nm, '_file'),
          substitute(
            get_source(SRC, cfg_paths),
            list(SRC = source_key(utils::modifyList(list(subfolder = 'records'), mr)))
          ),
          format = 'file',
          cue = download_cue(mr$refresh, freeze)
        ),
        tar_target_raw(
          nm,
          substitute(
            read_mortality_records(FILE, COLS, SOURCE, ORDER, SHEET),
            list(
              FILE = as.symbol(paste0(nm, '_file')),
              COLS = mr$columns,
              SOURCE = mr$source,
              ORDER = mr$date_order %||% 'dmy',
              SHEET = mr$sheet
            )
          )
        )
      )
    )
    mort_names <- c(mort_names, nm)
  }
  # the cleaning settings, with the record tables for the steps that use them
  clean_cfg <- substitute(
    add_record_tables(cfg_cleaning, CAP, MORT, CAPSRC, CAPCOL, HERD),
    list(
      CAP = if (!is.null(cap)) quote(capture_log) else NULL,
      MORT = if (length(mort_names)) {
        as.call(c(quote(list), purrr::map(mort_names, as.symbol)))
      } else {
        NULL
      },
      CAPSRC = cap$source,
      CAPCOL = cap$collar_column %||% 'collar_id',
      HERD = cfg$locations$herd
    )
  )

  # optional: only the herds in locations: herd: keep:, before cleaning
  herd_keep <- length(unlist(cfg$locations$herd$keep)) > 0
  keep_herds_call <- function(expr) {
    if (herd_keep) {
      substitute(keep_herds(X, HERD), list(X = expr, HERD = cfg$locations$herd))
    } else {
      expr
    }
  }
  herd_targets <- if (herd_keep) {
    # fixes and animals of each herd, and whether kept (counts only)
    list(tar_target(herd_selection, attr(locations_raw, 'herd_selection')))
  }

  clean_targets <- if (is.null(premade)) {
    combine <- substitute(
      combine_locations(SRCS, cfg_source_duplicates, cfg_project$crs, KEEP),
      list(
        SRCS = as.call(c(quote(list), purrr::map(src_names, as.symbol))),
        KEEP = unlist(cfg$locations$keep_spaces)
      )
    )
    combine <- keep_herds_call(combine)
    c(
      rec_targets,
      herd_targets,
      list(
        tar_target_raw('locations_raw', combine),
        tar_target_raw(
          'locations_clean',
          substitute(clean_locations(locations_raw, CFG, cfg_project$crs), list(CFG = clean_cfg))
        ),
        # what the corrections did to each animal (capture log, recorded deaths, long
        # silences), and a lookup of animals, IDs and collars, for reporting to the
        # data owners; written to outputs/ (restricted storage, not git)
        tar_target(animal_decisions, attr(locations_clean, 'decisions')),
        tar_target(
          animal_decisions_file,
          write_decisions(
            animal_decisions,
            file.path(cfg_paths$outputs, cfg_project$name, 'decisions', 'animal_decisions.csv')
          ),
          format = 'file'
        ),
        tar_target_raw(
          'animal_lookup',
          substitute(
            make_animal_lookup(CAP, locations_clean, CAPCOL),
            list(
              CAP = if (!is.null(cap)) quote(capture_log) else NULL,
              CAPCOL = cap$collar_column %||% 'collar_id'
            )
          )
        ),
        tar_target(
          animal_lookup_file,
          write_decisions(
            animal_lookup,
            file.path(cfg_paths$outputs, cfg_project$name, 'decisions', 'animal_lookup.csv')
          ),
          format = 'file'
        ),
        tar_target(mortality_check, check_mortality(locations_raw, locations_clean)),
        tar_target(flag_summary, summarize_flags(locations_clean, locations_raw))
      )
    )
  } else {
    # premade cleaned locations, downloaded apart from any older file of the same name
    premade <- utils::modifyList(list(subfolder = 'premade'), premade)
    c(
      premade_file_targets(
        'locations_premade_file',
        premade,
        cfg,
        tar_cue(mode = if (isTRUE(premade$refresh)) 'always' else 'thorough')
      ),
      list(
        tar_target_raw(
          'locations_clean',
          keep_herds_call(substitute(
            read_premade_locations(locations_premade_file, SRC, cfg_project$crs),
            list(SRC = premade)
          ))
        ),
        tar_target(flag_summary, summarize_flags(locations_clean))
      )
    )
  }

  sa_src <- cfg$locations$study_area$source
  sa_add <- cfg$locations$study_area$add
  sa_targets <- if (is.null(sa_src) && !is.null(sa_add)) {
    # buffered fixes joined with other polygons (e.g. herd ranges): a source, or
    # the file made by another target of the project's pipeline (add: {target: name})
    add_cmd <- if (!is.null(sa_add[['target']])) {
      as.symbol(sa_add[['target']])
    } else {
      substitute(get_source(SRC, cfg_paths), list(SRC = sa_add))
    }
    list(
      tar_target_raw('study_area_add_file', add_cmd, format = 'file'),
      tar_terra_vect(
        study_area,
        make_study_area(
          locations_clean,
          cfg_study_area,
          file = NULL,
          crs = cfg_project$crs,
          add = study_area_add_file
        )
      )
    )
  } else if (is.null(sa_src)) {
    list(
      tar_terra_vect(
        study_area,
        make_study_area(locations_clean, cfg_study_area, file = NULL, crs = cfg_project$crs)
      )
    )
  } else {
    c(
      premade_file_targets('study_area_file', sa_src, cfg),
      tar_terra_vect(
        study_area,
        make_study_area(
          locations_clean,
          cfg_study_area,
          file = study_area_file,
          crs = cfg_project$crs
        )
      )
    )
  }
  ext_src <- cfg$locations$study_area$extended$source
  # freeze: true keeps the extended study area as built, so changes to the
  # locations do not move it (and the templates and every layer built on it)
  ext_cue <- if (isTRUE(cfg$locations$study_area$extended$freeze)) {
    tar_cue(mode = 'never')
  } else {
    tar_cue()
  }
  ext_targets <- if (is.null(ext_src)) {
    list(
      tar_terra_vect(
        study_area_extended,
        make_study_area_extended(study_area, cfg_study_area$extended),
        cue = ext_cue
      )
    )
  } else {
    c(
      premade_file_targets('study_area_extended_file', ext_src, cfg, ext_cue),
      tar_terra_vect(
        study_area_extended,
        make_study_area_extended(
          study_area,
          cfg_study_area$extended,
          file = study_area_extended_file
        ),
        cue = ext_cue
      )
    )
  }

  # locations: premade_write: and premade_upload: the premade files (cleaned locations and
  # study areas, zipped) for a later phase, rewritten and uploaded whenever they change
  write_targets <- if (is.null(premade) && isTRUE(cfg$locations$premade_write)) {
    c(
      list(
        tar_target_raw(
          'premade_files',
          quote(
            write_premade_files(
              locations_clean,
              study_area,
              study_area_extended,
              cfg_project$name,
              cfg_study_area$buffer_m,
              file.path(cfg_paths$outputs, cfg_project$name, 'premade')
            )
          ),
          format = 'file'
        )
      ),
      if (isTRUE(cfg$locations$premade_upload)) {
        list(
          tar_target_raw(
            'premade_upload',
            substitute(
              upload_premade_files(premade_files, FOLDERS, cfg_project$name, EMAIL),
              list(FOLDERS = cfg$locations$premade_folder, EMAIL = cfg$run$google_email)
            )
          )
        )
      }
    )
  }

  c(
    src_targets,
    clean_targets,
    list(
      tar_target(cleaning_log, attr(locations_clean, 'cleaning_log')),
      tar_target(mortality_rules, mortality_status_rules())
    ),
    sa_targets,
    ext_targets,
    write_targets,
    list(
      tar_target(
        locations,
        crop_locations(drop_date_only(locations_clean), study_area, cfg_crop_method) |>
          finish_locations(cfg_finish)
      ),
      # animals by source, jurisdiction, study and herd, to check the names (counts only)
      tar_target(
        herd_check,
        locations[, .(animals = data.table::uniqueN(id)), keyby = .(source, juris, study, herd)]
      ),
      # hours between fixes, by animal and by each fix_intervals: by column (to choose tracks: rate_hours)
      tar_target_raw(
        'fix_intervals',
        substitute(
          summarize_fix_intervals(locations, BY),
          list(BY = cfg$locations$fix_intervals$by %||% list('source', 'herd'))
        )
      ),
      # warns if cleaned fixes come within the buffer width of the extended study area's edge
      tar_target(
        study_area_check,
        check_extended_area(
          locations_clean,
          study_area_extended,
          cfg_study_area$extended$buffer_m,
          cfg_project$name,
          cfg_project$crs
        )
      )
    )
  )
}

#' @title Name of a location source's targets
#' @description `locations_source_<name>`, with characters other than letters,
#'   digits and `_` in the name replaced by `_`. Named this way, adding, removing
#'   or reordering sources does not rename (and so rerun) the others. A source
#'   without a `name` is named by its position in `locations: sources` instead.
#' @param src named list. One source's settings.
#' @param i integer. The source's position in `locations: sources`.
#' @return character.
#' @keywords internal
#' @noRd
source_target_name <- function(src, i) {
  nm <- src$name %||% ''
  paste0('locations_source_', if (nzchar(nm)) gsub('[^A-Za-z0-9_]', '_', nm) else i)
}

#' @title The settings that say which file a source is
#' @description The parts of a source's settings that [get_source()] uses to
#'   find or download its file. Only these go into a download target's
#'   command, so editing the source's other settings (e.g. `columns`, `herd`)
#'   reads the file again but does not download it again.
#' @param src named list. One source's settings.
#' @return named list.
#' @keywords internal
#' @noRd
source_key <- function(src) {
  src[intersect(
    c('path', 'url', 'target_file', 'archive', 'fun', 'subfolder', 'refresh'),
    names(src)
  )]
}

#' @title When a download target runs again
#' @param refresh logical. The source's `refresh` setting: TRUE downloads it
#'   again every run.
#' @param freeze logical. `locations: freeze_downloads`: TRUE runs a download
#'   again only if its file is missing or has changed, not when the source's
#'   settings, `paths:` or the package's code change.
#' @return A [targets::tar_cue()].
#' @keywords internal
#' @noRd
download_cue <- function(refresh, freeze) {
  if (isTRUE(refresh)) {
    tar_cue(mode = 'always')
  } else if (isTRUE(freeze)) {
    tar_cue(command = FALSE, depend = FALSE)
  } else {
    tar_cue()
  }
}

#' @title Targets for a premade file
#' @description The file's target (`get_source()`, `format = "file"`) and, with
#'   `locations: premade_check: true` and a Google Drive link, a target
#'   `<name>_drive` that checks the file's checksum on Drive every run
#'   ([drive_file_version()]). The file target depends on it, so the file is
#'   downloaded again (afresh) only when it changed on Drive. Not with a cue
#'   that never reruns (a frozen extended study area).
#' @param name character. The file target's name.
#' @param src named list. The source (`path`, or `url` with `target_file`, ...).
#' @param cfg named list. The settings.
#' @param cue a `tar_cue()`, or NULL for the default.
#' @return list of targets.
#' @keywords internal
#' @noRd
premade_file_targets <- function(name, src, cfg, cue = NULL) {
  check <- isTRUE(cfg$locations$premade_check) &&
    is_drive_url(src$url %||% NA_character_) &&
    !identical(cue$mode, 'never')
  cue <- cue %||% targets::tar_option_get('cue')
  if (!check) {
    return(list(tar_target_raw(
      name,
      substitute(get_source(SRC, cfg_paths), list(SRC = src)),
      format = 'file',
      cue = cue
    )))
  }
  drive <- paste0(name, '_drive')
  list(
    tar_target_raw(
      drive,
      substitute(drive_file_version(URL, EMAIL), list(URL = src$url, EMAIL = cfg$run$google_email)),
      cue = tar_cue(mode = 'always')
    ),
    tar_target_raw(
      name,
      substitute(
        {
          DRIVE
          get_source(SRC, cfg_paths)
        },
        list(DRIVE = as.symbol(drive), SRC = utils::modifyList(src, list(refresh = TRUE)))
      ),
      format = 'file',
      cue = cue
    )
  )
}
