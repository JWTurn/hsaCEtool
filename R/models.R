# === iSSA models: model tables, fits and coefficients -----------------------------------
# Comparable to the caribouiSSA SpaDES module and NMC_CEtool scripts/6-iSSA.R.
# Models are set in `model:` (config/<project>.yaml). Each model is named by its
# key under `model: models:` (e.g. full, full_winter, simple_yt); the name is
# chosen by the user, is not the project name, and is used in the model's target
# names (model_data_<name>, model_fit_<name>, model_coefs_<name>) and output files
# (outputs/<project>/models/<name>_*.csv).
#
# A model's table holds only what its formula uses, with animal IDs replaced by
# codes and no positions, dates or times, so the fitted model can be shared (see
# AGENTS.md). The table linking codes to animal IDs (animal_codes) is confidential.

# columns that place an animal in space or time; never allowed in a model table
model_private_columns <- c('x1_', 'y1_', 'x2_', 'y2_', 't1_', 't2_', 'x_', 'y_', 't_')

#' @title Read a model formula written as text
#' @description The formula is made in a bare environment, so a fitted model does
#'   not keep a copy of the data or other objects around it.
#' @param text character. A glmmTMB formula, e.g. "case_ ~ -1 + x + (1 | indiv_step_id)".
#' @return formula.
#' @author Julie W. Turner
#' @keywords internal
#' @noRd
model_formula <- function(text) {
  e <- tryCatch(str2lang(text), error = function(err) {
    stop('model formula could not be read: ', conditionMessage(err), call. = FALSE)
  })
  if (!is.call(e) || !identical(e[[1]], as.name('~')) || length(e) != 3) {
    stop('model formula must have a response, e.g. case_ ~ ...', call. = FALSE)
  }
  eval(e, envir = baseenv())
}

#' @title Random-effect terms of a formula
#' @description Each `(lhs | group)` term: the grouping variable(s) and whether
#'   the term is an intercept only (`1 | group`).
#' @param f formula.
#' @return data.table: `term` (text), `group` and `intercept_only`.
#' @keywords internal
#' @noRd
model_bars <- function(f) {
  bars <- list()
  walk <- function(e) {
    if (!is.call(e)) {
      return(invisible())
    }
    if (identical(e[[1]], as.name('|')) || identical(e[[1]], as.name('||'))) {
      bars[[length(bars) + 1]] <<- e
      return(invisible())
    }
    for (a in as.list(e)[-1]) {
      walk(a)
    }
  }
  walk(f[[length(f)]])
  data.table::data.table(
    term = purrr::map_chr(bars, function(b) paste(deparse(b), collapse = '')),
    group = purrr::map_chr(bars, function(b) paste(all.vars(b[[3]]), collapse = ':')),
    intercept_only = purrr::map_lgl(bars, function(b) identical(b[[2]], 1) || identical(b[[2]], 1L))
  )
}

#' @title Check the model settings
#' @description Called by [read_config()], so mistakes show before a run starts.
#' @param mcfg named list. The `model:` settings.
#' @param n_made integer. Random steps made per used step (`tracks: n_random`).
#' @param seasons data.table. The season table ([read_seasons()]).
#' @return character. Problems found (empty if none).
#' @author Julie W. Turner
#' @keywords internal
#' @noRd
check_model_settings <- function(mcfg, n_made, seasons) {
  out <- character()
  add <- function(...) out <<- c(out, paste0('model: ', ...))
  if (!is.null(mcfg$seasons)) {
    add(
      'seasons: season dates are now set in a season table (model: season_table: and season_set:; ',
      'see the package\'s config/README.md)'
    )
  }
  sets <- unique(seasons$set)
  default_set <- mcfg$season_set %||% ''
  if (!default_set %in% sets) {
    add(
      'season_set: "',
      default_set,
      '" is not a set in the season table (',
      paste(sets, collapse = ', '),
      ')'
    )
  }
  rules <- c('sum', 'min', 'max', 'mean')
  for (nm in names(mcfg$groups)) {
    g <- mcfg$groups[[nm]]
    if (!is.list(g) || length(g) != 1 || !names(g) %in% rules || length(unlist(g)) < 1) {
      add(
        'groups: ',
        nm,
        ' must be {rule: [layers]}, with rule one of ',
        paste(rules, collapse = ', ')
      )
    }
  }
  cap <- mcfg$distance_cap
  if (length(cap) && (!is.numeric(cap$beyond_km) || !is.numeric(cap$set_to_km))) {
    add('distance_cap needs numbers for beyond_km and set_to_km (or distance_cap: null)')
  }
  if (!is.null(cap$columns)) {
    add(
      'distance_cap: columns is no longer used: a capped distance is named with _adj in the formula ',
      '(e.g. dist_paved_240_adj_end), so remove columns and add _adj to the capped distances'
    )
  }
  for (nm in names(mcfg$models)) {
    m <- mcfg$models[[nm]]
    if (!grepl('^[A-Za-z][A-Za-z0-9_]*$', nm)) {
      add(
        'models: "',
        nm,
        '" is not a usable name: use letters, numbers and _ only, starting with a letter'
      )
    }
    f <- tryCatch(model_formula(m$formula %||% ''), error = function(e) conditionMessage(e))
    if (is.character(f)) {
      add('models: ', nm, ': ', f)
    } else {
      bars <- model_bars(f)
      if (!any(bars$group == 'indiv_step_id' & bars$intercept_only)) {
        add('models: ', nm, ': the formula needs (1 | indiv_step_id), the intercept of each step')
      }
      adj <- grep(adj_pattern, all.vars(f), value = TRUE)
      if (length(adj) && !length(cap)) {
        add(
          'models: ',
          nm,
          ': ',
          paste(adj, collapse = ', '),
          ' (capped distances, _adj) need model: distance_cap:'
        )
      }
      bad <- intersect(all.vars(f), model_private_columns)
      if (length(bad)) {
        add(
          'models: ',
          nm,
          ': positions and times cannot be in a model (',
          paste(bad, collapse = ', '),
          ')'
        )
      }
    }
    n <- m$n_random
    if (!is.numeric(n) || length(n) != 1 || n < 1 || n > n_made) {
      add('models: ', nm, ': n_random must be a number from 1 to ', n_made, ' (tracks: n_random)')
    }
    m_set <- m$season_set %||% default_set
    if (!is.null(m$season_set) && !m$season_set %in% sets) {
      add(
        'models: ',
        nm,
        ': season_set "',
        m$season_set,
        '" is not a set in the season table (',
        paste(sets, collapse = ', '),
        ')'
      )
    }
    s <- unlist(m$seasons %||% 'all')
    in_set <- c(seasons$season[seasons$set == m_set], 'other')
    if (!identical(s, 'all') && length(setdiff(s, in_set))) {
      add(
        'models: ',
        nm,
        ': seasons must be all or names from season set ',
        m_set,
        ' (',
        paste(in_set, collapse = ', '),
        ')'
      )
    }
    if (!is.null(m$fit) && !isTRUE(m$fit) && !isFALSE(m$fit) && !identical(m$fit, 'cluster')) {
      add('models: ', nm, ': fit must be true, false or cluster')
    }
    if (!is.null(m$export) && !isTRUE(m$export) && !isFALSE(m$export)) {
      add('models: ', nm, ': export must be true or false')
    }
    if (identical(m$fit, 'cluster') && isFALSE(m$export)) {
      add('models: ', nm, ': fit: cluster always exports its table (leave out export: false)')
    }
    if (!is.null(m$upload) && !isTRUE(m$upload) && !isFALSE(m$upload)) {
      add('models: ', nm, ': upload must be true or false')
    }
    if (isTRUE(m$upload) && isFALSE(m$fit)) {
      add('models: ', nm, ': upload: true needs a fit (not fit: false)')
    }
    if (isTRUE(m$upload) && !nzchar(mcfg$upload_folder %||% '')) {
      add('models: ', nm, ': upload: true needs model: upload_folder: (a Drive folder)')
    }
    if (
      !is.null(m$random_na) && !identical(m$random_na, 'replace') && !identical(m$random_na, 'keep')
    ) {
      add('models: ', nm, ': random_na must be replace or keep')
    }
    fill <- m$na_fill
    if (
      !is.null(fill) &&
        (is.null(names(fill)) ||
          !all(purrr::map_lgl(fill, function(v) is.numeric(v) && length(v) == 1)))
    ) {
      add(
        'models: ',
        nm,
        ': na_fill must name covariates with one number each, e.g. {forest_age_90_end: 180}'
      )
    }
    if (!is.null(m$control)) {
      ctrl_ok <- names(formals(glmmTMB::glmmTMBControl))
      if (!is.list(m$control) || is.null(names(m$control)) || any(!names(m$control) %in% ctrl_ok)) {
        add(
          'models: ',
          nm,
          ': control must be named glmmTMBControl() settings, e.g. ',
          '{optCtrl: {iter.max: 1000, eval.max: 1000}}'
        )
      }
    }
    if (nzchar(m$subset %||% '')) {
      ok <- tryCatch(
        {
          str2lang(m$subset)
          TRUE
        },
        error = function(e) FALSE
      )
      if (!ok) add('models: ', nm, ': subset could not be read')
    }
  }
  out
}

#' @title Season of each step
#' @description By the date the step starts, as month-day (UTC). A season may
#'   cross the new year (e.g. winter 11-01 to 04-15). The first season listed
#'   that holds a date wins; dates in no season are "other".
#' @param t POSIXct. Step start times.
#' @param seasons named list. Each a pair of month-day dates (start, end), inclusive.
#' @return character.
#' @author Julie W. Turner
#' @keywords internal
#' @noRd
season_of <- function(t, seasons) {
  md <- format(t, '%m-%d', tz = 'UTC')
  out <- rep(NA_character_, length(md))
  for (nm in names(seasons)) {
    r <- unlist(seasons[[nm]])
    inside <- if (r[1] <= r[2]) md >= r[1] & md <= r[2] else md >= r[1] | md <= r[2]
    out[is.na(out) & inside] <- nm
  }
  out[is.na(out)] <- 'other'
  out
}

#' @title Codes for animal IDs
#' @description One code per animal (A0001, A0002, ...), in ID order. Models use
#'   the codes, so they can be shared; the table linking codes to IDs cannot.
#' @param ids character. Animal IDs (e.g. `steps$id`).
#' @return data.table: `id` and `code`.
#' @author Julie W. Turner
#' @export
make_animal_codes <- function(ids) {
  u <- sort(unique(as.character(ids)))
  data.table::data.table(
    id = u,
    code = sprintf(paste0('A%0', max(4, nchar(length(u))), 'd'), seq_along(u))
  )
}

#' @title Save the animal codes (confidential)
#' @param codes data.table from [make_animal_codes()].
#' @param out_dir character. Folder to write to (in outputs/, never shared publicly).
#' @return character. The file written.
#' @author Julie W. Turner
#' @export
write_animal_codes <- function(codes, out_dir) {
  reproducible::checkPath(out_dir, create = TRUE)
  file <- file.path(out_dir, 'animal_codes_CONFIDENTIAL.csv')
  data.table::fwrite(codes, file)
  file
}

#' @title Steps used by one model
#' @description Keeps the steps in `subset` and the model's seasons, each used
#'   step with all its random steps ([build_model_data()] picks the first
#'   `n_random`). Adds `season` and `yearseason` (e.g.
#'   2019_winter).
#' @param steps data.table from [prep_steps()].
#' @param model named list. One model's settings.
#' @param seasons named list. The model's seasons ([season_dates()]).
#' @param cols character. Step columns to keep.
#' @return data.table with `row` (row number in `steps`), in the order of `steps`.
#' @author Julie W. Turner
#' @keywords internal
#' @noRd
select_model_steps <- function(steps, model, seasons, cols) {
  rows <- seq_len(nrow(steps))
  if (nzchar(model$subset %||% '')) {
    keep <- eval(str2lang(model$subset), steps, baseenv())
    if (!is.logical(keep) || length(keep) != nrow(steps)) {
      stop('model subset must give TRUE or FALSE for each step: ', model$subset, call. = FALSE)
    }
    rows <- which(keep)
  }
  s <- steps[rows, unique(c('case_', 'indiv_step_id', 'year', 't1_', cols)), with = FALSE]
  data.table::set(s, j = 'row', value = rows)
  s[, season := season_of(t1_, seasons)]
  s[, yearseason := paste(year, season, sep = '_')]
  wanted <- unlist(model$seasons %||% 'all')
  if (!identical(wanted, 'all')) {
    s <- s[season %in% wanted]
  }
  s <- s[indiv_step_id %in% s[case_ == TRUE, indiv_step_id]]
  s[, t1_ := NULL]
  s[]
}

# a capped distance: a covariate whose name ends in _adj_start or _adj_end
adj_pattern <- '_adj_(start|end)$'

#' @title Extracted columns each covariate is made from
#' @description A covariate is either an extracted column (e.g.
#'   `dist_paved_240_end`) or a group from `model: groups:` with a resolution and
#'   start or end (e.g. `prop_forest_240_end`, made from each of the group's
#'   layers with `_240_end`).
#' @param vars character. Covariate names.
#' @param groups named list. `model: groups:`.
#' @return named list: for each covariate, its extracted columns and `rule`
#'   (NULL for a plain column).
#' @keywords internal
#' @noRd
covariate_sources <- function(vars, groups) {
  stats::setNames(
    purrr::map(vars, function(v) {
      g <- names(groups)[startsWith(v, paste0(names(groups), '_'))]
      if (!length(g)) {
        return(list(cols = v, rule = NULL))
      }
      g <- g[which.max(nchar(g))]
      list(
        cols = paste0(unlist(groups[[g]]), substring(v, nchar(g) + 1)),
        rule = names(groups[[g]])
      )
    }),
    vars
  )
}

#' @title Combine columns by a rule, row by row
#' @param DT data.table.
#' @param cols character. Columns to combine.
#' @param rule character. sum, min, max or mean (missing values ignored; NA if all are).
#' @return numeric.
#' @keywords internal
#' @noRd
combine_columns <- function(DT, cols, rule) {
  x <- purrr::map(cols, function(cl) as.numeric(DT[[cl]]))
  n <- Reduce(`+`, purrr::map(x, function(v) !is.na(v)))
  out <- switch(
    rule,
    sum = Reduce(`+`, purrr::map(x, function(v) data.table::fcoalesce(v, 0))),
    mean = Reduce(`+`, purrr::map(x, function(v) data.table::fcoalesce(v, 0))) / pmax(n, 1),
    min = Reduce(function(a, b) pmin(a, b, na.rm = TRUE), x),
    max = Reduce(function(a, b) pmax(a, b, na.rm = TRUE), x)
  )
  out[n == 0] <- NA_real_
  out
}

#' @title Read some columns of the extracted values, for some steps
#' @param files character. Parquet files from [write_extracted_year()].
#' @param cols character. Columns wanted.
#' @param rows integer. Row numbers in `steps` wanted.
#' @return data.table with `row` and `cols`.
#' @keywords internal
#' @noRd
read_extracted <- function(files, cols, rows) {
  data.table::rbindlist(purrr::map(files, function(f) {
    x <- data.table::as.data.table(nanoparquet::read_parquet(f, col_select = c('row', cols)))
    x[, row := as.integer(row)]
    x[row %in% rows]
  }))
}

#' @title Make one model's table
#' @description Builds the table a model is fitted to, with only what its
#'   formula uses:
#'   1. steps in the model's `subset` and `seasons`, each used step with all
#'      its random steps (`select_model_steps()`);
#'   2. the covariates in the formula, read from the extracted values; groups
#'      from `model: groups:` are made here (e.g. `prop_forest_240_end`);
#'   3. capped distances (`model: distance_cap:`): each covariate named with
#'      `_adj` (e.g. `dist_paved_240_adj_end`) is a copy of the covariate
#'      without it (`dist_paved_240_end`), except that a step whose START is
#'      more than `beyond_km` from that disturbance (`dist_paved_240_start`)
#'      gets `set_to_km` for the used step and all its random steps. The start
#'      is the same for all of them, so this does not depend on where the
#'      animal went. The covariate without `_adj` is not changed;
#'   4. missing values, with a warning naming the columns: a step whose used
#'      step has one is dropped. A random step with one is skipped, and the
#'      next random step is used instead (`random_na: replace`, the default),
#'      or kept as it is (`random_na: keep`; glmmTMB leaves it out when fitting).
#'      First, covariates in `na_fill` (e.g. `{forest_age_90_end: 180}`) get the
#'      value given where missing, and a column `<name>_na` is 1 there and 0
#'      elsewhere, for the formula to use (e.g. a "no stand age" term);
#'   5. each used step keeps its first `n_random` random steps: with no missing
#'      values (fewer only if not enough are left; counted in the log), or with
#'      `random_na: keep`, the first `n_random` as they come;
#'   6. animal IDs are replaced by codes (in `id` and in `indiv_step_id`),
#'      and the table is checked for positions, times and animal IDs.
#'   Steps 2 to 5 are done one year (extracted file) at a time, to limit
#'   memory; a used step and its random steps share a year (of the step's
#'   end), so they are always in the same file. Text columns stay text here;
#'   [fit_issa()] makes them factors just before fitting.
#' @param steps data.table from [prep_steps()].
#' @param files character. Parquet files from [write_extracted_year()].
#' @param codes data.table from [make_animal_codes()].
#' @param common named list. `model:` settings `groups` and `distance_cap`, and
#'   `seasons`: the model's seasons ([season_dates()]).
#' @param model named list. This model's settings (formula, n_random, random_na, na_fill,
#'   seasons, subset).
#' @return list: `data` (data.table, in the order of `steps`) and `log`
#'   (data.table: what was kept, adjusted and dropped).
#' @author Julie W. Turner
#' @export
build_model_data <- function(steps, files, codes, common, model) {
  f <- model_formula(model$formula)
  vars <- all.vars(f)
  step_vars <- intersect(vars, names(steps))
  derived <- c('season', 'yearseason')
  fill <- model$na_fill %||% list()
  flags <- sprintf('%s_na', names(fill))
  cov <- setdiff(vars, c(step_vars, derived, flags))
  if (length(setdiff(names(fill), cov))) {
    stop(
      'na_fill names covariates the formula does not use: ',
      paste(setdiff(names(fill), cov), collapse = ', '),
      call. = FALSE
    )
  }
  s <- select_model_steps(steps, model, common$seasons %||% list(), unique(c('id', step_vars)))
  log <- list(
    data.table::data.table(what = 'steps kept (used)', n = s[case_ == TRUE, .N]),
    data.table::data.table(what = 'rows available (used + all random)', n = nrow(s))
  )

  # covariates: extracted columns, groups made from them, and for capped distances
  # (_adj) the values they are copied from and the start values the cap uses
  cap <- common$distance_cap
  capped <- grep(adj_pattern, cov, value = TRUE)
  if (length(capped) && !length(cap)) {
    stop(
      'model formula uses capped distances (',
      paste(capped, collapse = ', '),
      ') but model: distance_cap: is null',
      call. = FALSE
    )
  }
  uncapped <- sub(adj_pattern, '_\\1', capped)
  starts <- sub('_(start|end)$', '_start', uncapped)
  made <- unique(c(setdiff(cov, capped), uncapped, starts))
  plain <- grep('^dist_', setdiff(cov, capped), value = TRUE)
  if (length(cap) && length(plain)) {
    message(
      'Distances not capped (name them with _adj to cap them): ',
      paste(plain, collapse = ', ')
    )
  }
  src <- covariate_sources(made, common$groups %||% list())
  need <- unique(unlist(purrr::map(src, 'cols')))
  have <- nanoparquet::read_parquet_schema(files[1])$name
  miss <- setdiff(need, have)
  if (length(miss)) {
    stop(
      'model formula uses columns that were not extracted: ',
      paste(miss, collapse = ', '),
      '. Use layer names with resolution and _start or _end (see outputs/<project>/availability.csv),',
      ' or groups from model: groups:',
      call. = FALSE
    )
  }
  grouped <- purrr::keep(src, function(x) !is.null(x$rule))
  keep_cols <- unique(c('case_', 'indiv_step_id', 'id', setdiff(vars, 'id'), flags))
  check_cols <- setdiff(keep_cols, 'id')
  n_random <- model$n_random
  keep_na <- identical(model$random_na, 'keep')

  # one year at a time
  parts <- purrr::map(files, function(fl) {
    x <- read_extracted(fl, need, s$row)
    if (!nrow(x)) {
      return(NULL)
    }
    x <- x[s, on = 'row', nomatch = NULL]
    data.table::setorder(x, row)
    for (v in names(grouped)) {
      data.table::set(x, j = v, value = combine_columns(x, grouped[[v]]$cols, grouped[[v]]$rule))
    }

    # capped distances (_adj): a copy, capped by where each step starts
    n_far <- purrr::map_int(seq_along(capped), function(i) {
      v <- capped[i]
      st <- x[[starts[i]]]
      far <- unique(x$indiv_step_id[x$case_ & !is.na(st) & st > cap$beyond_km * 1000])
      data.table::set(x, j = v, value = as.numeric(x[[uncapped[i]]]))
      data.table::set(x, i = which(x$indiv_step_id %in% far), j = v, value = cap$set_to_km * 1000)
      length(far)
    })

    # na_fill: the value given where missing, and a 0/1 column <name>_na
    for (v in names(fill)) {
      miss <- is.na(x[[v]])
      data.table::set(x, j = paste0(v, '_na'), value = as.numeric(miss))
      data.table::set(x, i = which(miss), j = v, value = fill[[v]])
    }

    # missing values: drop the step at a used step; at a random step, skip the row
    # (random_na: replace) or keep it (random_na: keep)
    na_row <- !stats::complete.cases(x[, check_cols, with = FALSE])
    nas <- purrr::map(check_cols, function(cl) {
      c(used = sum(is.na(x[[cl]]) & x$case_), random = sum(is.na(x[[cl]]) & !x$case_))
    })
    bad <- unique(x$indiv_step_id[x$case_ & na_row])
    skipped <- sum(na_row & !x$case_ & !x$indiv_step_id %in% bad)
    x <- x[(keep_na | !na_row) & !indiv_step_id %in% bad, c('row', keep_cols), with = FALSE]

    # first n_random random steps of each step (complete ones, unless random_na: keep)
    x[, .k := cumsum(!case_), by = indiv_step_id]
    x <- x[case_ | .k <= n_random]
    x[, .k := NULL]
    if (keep_na) {
      skipped <- sum(!x$case_ & !stats::complete.cases(x[, check_cols, with = FALSE]))
    }
    list(data = x, n_far = n_far, nas = nas, bad = length(bad), skipped = skipped)
  })
  parts <- purrr::compact(parts)
  s <- data.table::rbindlist(purrr::map(parts, 'data'))
  data.table::setorder(s, row)
  s[, row := NULL]

  for (i in seq_along(capped)) {
    log[[length(log) + 1]] <- data.table::data.table(
      what = paste0(
        capped[i],
        ': steps starting > ',
        cap$beyond_km,
        ' km away, set to ',
        cap$set_to_km,
        ' km'
      ),
      n = sum(purrr::map_int(parts, function(p) p$n_far[i]))
    )
  }
  for (v in flags) {
    log[[length(log) + 1]] <- data.table::data.table(
      what = paste0(v, ': filled, in the model (', c('used', 'random'), ')'),
      n = c(sum(s[[v]] == 1 & s$case_), sum(s[[v]] == 1 & !s$case_))
    )
  }
  nas <- purrr::map(seq_along(check_cols), function(j) {
    Reduce(`+`, purrr::map(parts, function(p) p$nas[[j]]))
  })
  nas <- stats::setNames(nas, check_cols)[purrr::map_lgl(nas, function(n) sum(n) > 0)]
  if (length(nas)) {
    warning(
      'model table has missing values (steps dropped or random steps ',
      if (keep_na) 'kept with them' else 'replaced',
      '; see the data log): ',
      paste(
        sprintf(
          '%s (%d used, %d random)',
          names(nas),
          purrr::map_int(nas, 1),
          purrr::map_int(nas, 2)
        ),
        collapse = '; '
      ),
      call. = FALSE
    )
  }
  complete <- stats::complete.cases(s[, check_cols, with = FALSE])
  n_rand <- s[, .(n = sum(!case_ & complete[.I])), by = indiv_step_id]
  log[[length(log) + 1]] <- data.table::data.table(
    what = c(
      'steps dropped: missing value at the used step',
      if (keep_na) {
        'random steps kept with a missing value (left out when fitting)'
      } else {
        'random steps skipped: missing value (later random steps used instead)'
      },
      paste0('steps with fewer than ', n_random, ' complete random steps')
    ),
    n = c(
      sum(purrr::map_int(parts, 'bad')),
      sum(purrr::map_int(parts, 'skipped')),
      n_rand[n < n_random, .N]
    )
  )
  rm(parts, n_rand, complete)

  # animal codes in place of IDs, also in the step IDs (<id>_<step> becomes <code>_<step>)
  s[
    codes,
    on = 'id',
    `:=`(indiv_step_id = paste0(i.code, substring(indiv_step_id, nchar(id) + 1L)), id = i.code)
  ]
  check_model_data(s, codes)
  log[[length(log) + 1]] <- data.table::data.table(
    what = c('animals', 'steps in the model (used)', 'rows in the model'),
    n = c(data.table::uniqueN(s$id), s[case_ == TRUE, .N], nrow(s))
  )
  list(data = s[], log = data.table::rbindlist(log))
}

#' @title Check a model table holds no positions, times or animal IDs
#' @param DT data.table. A model table.
#' @param codes data.table from [make_animal_codes()].
#' @return DT, invisibly; stops if a check fails.
#' @author Julie W. Turner
#' @keywords internal
#' @noRd
check_model_data <- function(DT, codes) {
  bad <- intersect(names(DT), model_private_columns)
  timed <- names(DT)[purrr::map_lgl(DT, function(x) inherits(x, c('POSIXt', 'Date')))]
  if (length(c(bad, timed))) {
    stop(
      'model table holds positions or times: ',
      paste(unique(c(bad, timed)), collapse = ', '),
      call. = FALSE
    )
  }
  if (
    'id' %in% names(DT) && (anyNA(DT$id) || any(DT$id %in% codes$id) || !all(DT$id %in% codes$code))
  ) {
    stop('model table holds animal IDs, not codes', call. = FALSE)
  }
  if (
    'indiv_step_id' %in% names(DT) && !all(sub('_[^_]*$', '', DT$indiv_step_id) %in% codes$code)
  ) {
    stop('model table step IDs (indiv_step_id) hold animal IDs, not codes', call. = FALSE)
  }
  invisible(DT)
}

#' @title Text and grouping columns as factors, just before fitting
#' @description Text columns, and the grouping columns of random terms (e.g.
#'   `indiv_step_id`), become factors with only the values present in the
#'   table. Done at this last stage so a value dropped earlier (e.g. a herd or
#'   season with no steps left) is not a factor level with no data. The
#'   response (`case_`) becomes 0/1.
#' @param DT data.table. A model table.
#' @param f formula.
#' @return data.table (a copy).
#' @author Julie W. Turner
#' @keywords internal
#' @noRd
as_model_factors <- function(DT, f) {
  d <- data.table::copy(DT)
  groups <- unlist(strsplit(model_bars(f)$group, ':', fixed = TRUE))
  cols <- union(
    names(d)[purrr::map_lgl(d, function(x) is.character(x) || is.factor(x))],
    intersect(groups, names(d))
  )
  for (cl in cols) {
    data.table::set(d, j = cl, value = factor(as.character(d[[cl]])))
  }
  if ('case_' %in% names(d)) {
    data.table::set(d, j = 'case_', value = as.integer(d$case_))
  }
  d
}

#' @title Fit an integrated step selection model (iSSA) with glmmTMB
#' @description The Poisson form of the conditional logistic model (Muff et
#'   al. 2020): the intercept of each step, `(1 | indiv_step_id)`, has its
#'   variance fixed at `step_sd`^2 (1e6 by default); every other random term
#'   is estimated. The terms are found from the formula, so `map` and `start`
#'   need not be written by hand. Text columns become factors first
#'   (`as_model_factors()`).
#' @param data data.table. `data` from [build_model_data()].
#' @param formula character. The model formula.
#' @param step_sd numeric. Fixed SD of the step intercepts.
#' @param control named list. Passed to [glmmTMB::glmmTMBControl()]; by
#'   default `rank_check = 'adjust'`, as in NMC_CEtool.
#' @return glmmTMB model.
#' @author Julie W. Turner
#' @export
fit_issa <- function(data, formula, step_sd = 1000, control = list(rank_check = 'adjust')) {
  f <- model_formula(formula)
  d <- as_model_factors(data, f)
  # random-term structure, from a small spread of steps (each term's number of variances)
  st <- levels(d$indiv_step_id)
  probe <- droplevels(d[
    indiv_step_id %in% st[unique(round(seq(1, length(st), length.out = min(length(st), 2000))))]
  ])
  p <- suppressWarnings(glmmTMB::glmmTMB(f, family = stats::poisson(), data = probe, doFit = FALSE))
  rm(probe)
  n_theta <- purrr::map_int(p$condReStruc, function(r) as.integer(r$blockNumTheta))
  bars <- model_bars(f)
  is_step <- bars$group == 'indiv_step_id' & bars$intercept_only
  if (sum(is_step) != 1 || length(n_theta) != nrow(bars)) {
    stop('the formula needs exactly one (1 | indiv_step_id) term', call. = FALSE)
  }
  which_term <- rep(seq_along(n_theta), n_theta)
  fixed <- is_step[which_term]
  theta_map <- ifelse(fixed, NA_integer_, cumsum(!fixed))
  theta_start <- ifelse(fixed, log(step_sd), 0)
  glmmTMB::glmmTMB(
    f,
    family = stats::poisson(),
    data = d,
    map = list(theta = factor(theta_map)),
    start = list(theta = theta_start),
    control = do.call(glmmTMB::glmmTMBControl, control)
  )
}

#' @title Coefficient tables of a fitted iSSA
#' @param fit glmmTMB model from [fit_issa()].
#' @param step_group character. The step grouping, left out of the per-group table.
#' @return list of data.tables: `fixed` (population-level estimates: term,
#'   estimate, se, z, p), `random` (SD of each random term by group) and
#'   `by_group` (each animal code's, or year's, coefficient: the
#'   population estimate plus its deviation). In a model whose fixed
#'   effects are by season (`season:x`, no `x` on its own), each deviation
#'   is added to every season's estimate, with one row per season.
#' @author Julie W. Turner
#' @export
model_coefficients <- function(fit, step_group = 'indiv_step_id') {
  cf <- summary(fit)$coefficients$cond
  fixed <- data.table::data.table(
    term = rownames(cf),
    estimate = cf[, 1],
    se = cf[, 2],
    z = cf[, 3],
    p = cf[, 4]
  )
  vc <- glmmTMB::VarCorr(fit)$cond
  base <- function(g) sub('[.][0-9]+$', '', g) # glmmTMB names repeated groups id, id.1, id.2, ...
  random <- data.table::rbindlist(purrr::imap(vc, function(v, g) {
    sdv <- attr(v, 'stddev')
    data.table::data.table(group = base(g), term = names(sdv), sd = unname(sdv))
  }))
  re <- glmmTMB::ranef(fit)$cond
  re <- re[base(names(re)) != step_group]
  by_group <- data.table::rbindlist(purrr::imap(re, function(r, g) {
    d <- data.table::as.data.table(r, keep.rownames = 'level')
    d <- data.table::melt(
      d,
      id.vars = 'level',
      variable.name = 'term',
      value.name = 'deviation',
      variable.factor = FALSE
    )
    d[, group := base(g)]
  }))
  list(fixed = fixed, random = random, by_group = group_coefficients(by_group, fixed))
}

#' @title Add the population estimate to each group's deviation
#' @description Matches each random-effect term to its fixed effect. A fixed
#'   effect named `season<level>:<term>` (from `season:x` with no `x` on its
#'   own) matches `<term>` once for each season, so the table gets a `season`
#'   column and one row per season. Without such terms the table is unchanged.
#' @param by_group data.table. group, level, term and deviation.
#' @param fixed data.table. term and estimate, from [model_coefficients()].
#' @return `by_group` with `coefficient` (and `season`, if any).
#' @author Julie W. Turner
#' @keywords internal
#' @noRd
group_coefficients <- function(by_group, fixed) {
  pat <- '^season([^:]+):(.+)$'
  est <- fixed[, .(term, estimate)]
  est[, season := ifelse(grepl(pat, term), sub(pat, '\\1', term), NA_character_)]
  est[!is.na(season), term := sub(pat, '\\2', term)]
  out <- est[by_group, on = 'term', allow.cartesian = TRUE]
  out[, coefficient := estimate + deviation]
  cols <- c('group', 'level', 'term', 'coefficient', 'deviation')
  if (all(is.na(out$season))) {
    out <- out[, ..cols]
  } else {
    out <- out[, c('group', 'level', 'season', cols[-(1:2)]), with = FALSE]
  }
  out[]
}

#' @title Save a model's coefficient tables and table log as CSV
#' @description With `seasons`, also saves the season table the model used
#'   ([model_season_table()]), e.g. so seasonal maps can be weighted by
#'   season length.
#' @param coefs list from [model_coefficients()].
#' @param log data.table. `log` from [build_model_data()].
#' @param name character. The model's name (its key under `model: models:`).
#' @param out_dir character. Folder to write to.
#' @param seasons named list or NULL. The model's seasons ([season_dates()]).
#' @param used character. The model's `seasons` setting: `all` or season names.
#' @return character. The files written: <name>_fixed.csv, <name>_random.csv,
#'   <name>_by_group.csv, <name>_data_log.csv and, with `seasons`,
#'   <name>_seasons.csv.
#' @author Julie W. Turner
#' @export
write_model_coefficients <- function(coefs, log, name, out_dir, seasons = NULL, used = 'all') {
  reproducible::checkPath(out_dir, create = TRUE)
  tabs <- c(coefs, list(data_log = log))
  if (length(seasons)) {
    tabs$seasons <- model_season_table(seasons, used)
  }
  files <- file.path(out_dir, paste0(name, '_', names(tabs), '.csv'))
  purrr::walk2(tabs, files, function(x, f) data.table::fwrite(x, f))
  files
}

#' @title A model's season table, with the days in each season
#' @description One row per season, in the order steps are given seasons
#'   (the first season listed that holds a date wins): its
#'   first and last day, `days` (days in a year, 365, that fall in it, so
#'   overlaps are counted once) and `used` (`TRUE` if the model kept that
#'   season's steps). Days in no season are a last row, `other`.
#' @param seasons named list. The model's seasons ([season_dates()]).
#' @param used character. `all` or the season names the model kept.
#' @return data.table: `season`, `start_month`, `start_day`, `end_month`,
#'   `end_day`, `days`, `used`.
#' @author Julie W. Turner
#' @export
model_season_table <- function(seasons, used = 'all') {
  used <- unlist(used %||% 'all')
  # every day of a year without 29 February, given its season as steps are
  day <- as.POSIXct(seq(as.Date('2021-01-01'), as.Date('2021-12-31'), by = 'day'), tz = 'UTC')
  n <- table(factor(season_of(day, seasons), levels = c(names(seasons), 'other')))
  md <- function(x, i) as.integer(purrr::map_chr(x, function(s) strsplit(s, '-')[[1]][i]))
  first <- purrr::map_chr(seasons, 1)
  last <- purrr::map_chr(seasons, 2)
  out <- data.table::data.table(
    season = names(seasons),
    start_month = md(first, 1),
    start_day = md(first, 2),
    end_month = md(last, 1),
    end_day = md(last, 2),
    days = as.integer(n[names(seasons)])
  )
  if (n[['other']] > 0) {
    out <- rbind(
      out,
      data.table::data.table(
        season = 'other',
        start_month = NA_integer_,
        start_day = NA_integer_,
        end_month = NA_integer_,
        end_day = NA_integer_,
        days = as.integer(n[['other']])
      )
    )
  }
  out[, used := identical(used, 'all') | season %in% used]
  out[]
}

#' @title Save a model's table, to fit it away from the pipeline
#' @description Saves what [fit_model_file()] needs, e.g. to fit a large model
#'   on an HPC cluster: the table and its log from [build_model_data()], the
#'   formula, `step_sd` and the model's seasons. The table holds only the
#'   formula's columns, coded animal IDs and no positions or times, so it may
#'   be copied to the cluster;
#'   the animal codes ([write_animal_codes()]) stay in restricted storage.
#' @param data list from [build_model_data()].
#' @param model named list. This model's settings (formula, step_sd, seasons).
#' @inheritParams write_model_coefficients
#' @return character. The file written, <out_dir>/<name>_table.rds.
#' @author Julie W. Turner
#' @export
write_model_table <- function(data, model, name, out_dir, seasons = NULL) {
  reproducible::checkPath(out_dir, create = TRUE)
  file <- file.path(out_dir, paste0(name, '_table.rds'))
  saveRDS(
    list(
      name = name,
      formula = model$formula,
      step_sd = model$step_sd %||% 1000,
      control = model$control,
      data = data$data,
      log = data$log,
      seasons = seasons,
      seasons_used = model$seasons %||% 'all'
    ),
    file
  )
  file
}

#' @title Fit a model from a saved table, e.g. in an HPC cluster job
#' @description Reads a file from [write_model_table()], fits it with
#'   [fit_issa()] and saves the fit and its coefficient tables
#'   ([write_model_coefficients()]). Reports the table size, time taken and
#'   whether the fit converged.
#' @param file character. A <name>_table.rds file from [write_model_table()].
#' @param out_dir character. Folder to write to.
#' @param threads integer. Cores glmmTMB may use (its `parallel` control).
#'   The table's `control` (the model's `control:` setting) is also used,
#'   on top of `rank_check = 'adjust'`; `threads` sets `parallel`.
#'   A one-row table, <name>_fit_info.csv, records what the fit was made
#'   from and with: the table file's MD5 checksum (so a fit can be matched to
#'   the table it came from), when it was fitted and how long it took, the
#'   threads, rows and animals, whether it converged and `pdHess`, and the R,
#'   hsaCEtool (with its GitHub commit, if installed from there), glmmTMB and
#'   TMB versions.
#' @return character, invisibly. The files written: <name>_fit.rds, the
#'   coefficient CSVs and <name>_fit_info.csv.
#' @author Julie W. Turner
#' @export
fit_model_file <- function(file, out_dir, threads = 1L) {
  x <- readRDS(file)
  message(
    x$name,
    ': ',
    nrow(x$data),
    ' rows, ',
    data.table::uniqueN(x$data$id),
    ' animals, ',
    threads,
    ' thread(s)'
  )
  t0 <- Sys.time()
  ctrl <- utils::modifyList(list(rank_check = 'adjust'), x$control %||% list())
  ctrl$parallel <- as.integer(threads)
  fit <- fit_issa(x$data, x$formula, step_sd = x$step_sd, control = ctrl)
  message(
    x$name,
    ': fitted in ',
    format(round(difftime(Sys.time(), t0, units = 'mins'), 1)),
    '; converged: ',
    fit$fit$convergence == 0,
    '; pdHess: ',
    isTRUE(fit$sdr$pdHess)
  )
  reproducible::checkPath(out_dir, create = TRUE)
  fit_file <- file.path(out_dir, paste0(x$name, '_fit.rds'))
  saveRDS(fit, fit_file)
  files <- write_model_coefficients(
    model_coefficients(fit),
    x$log,
    x$name,
    out_dir,
    x$seasons,
    x$seasons_used %||% 'all'
  )
  info_file <- file.path(out_dir, paste0(x$name, '_fit_info.csv'))
  data.table::fwrite(fit_info(x, file, fit, t0, threads), info_file)
  invisible(c(fit_file, files, info_file))
}

#' @title The fit of a `fit: cluster` model, copied back from the cluster
#' @description The files [fit_model_file()] wrote on the cluster,
#'   `<name>_fit.rds` and `<name>_fit_info.csv`, copied back to `dir`
#'   (outputs/<project>/models/hpc/). Stops, saying what to do, while either
#'   is missing.
#' @param dir character. Folder the fits are copied back to.
#' @param name character. Model name.
#' @param table character. The model's table file ([write_model_table()]).
#' @return character. The two files.
#' @author Julie W. Turner
#' @export
cluster_fit_files <- function(dir, name, table) {
  files <- file.path(dir, paste0(name, c('_fit.rds', '_fit_info.csv')))
  missing <- !file.exists(files)
  if (any(missing)) {
    stop(
      name,
      ' (fit: cluster) has no fit yet: fit ',
      basename(table),
      ' on the cluster with fit_model_file() and copy back ',
      paste(basename(files[missing]), collapse = ' and '),
      ' to ',
      dir,
      call. = FALSE
    )
  }
  files
}

#' @title Read a cluster fit, only if it was made from the current table
#' @description Reads the fit from [cluster_fit_files()] after checking that
#'   the table MD5 checksum in its `<name>_fit_info.csv` matches the model's
#'   current table, so a fit made from an older table is never used.
#' @param files character. The fit (.rds) and its fit info (.csv), from
#'   [cluster_fit_files()].
#' @inheritParams cluster_fit_files
#' @return The fit, as from [fit_issa()].
#' @author Julie W. Turner
#' @export
read_cluster_fit <- function(files, table, name) {
  info <- data.table::fread(files[2], colClasses = 'character')
  md5 <- unname(tools::md5sum(table))
  if (nrow(info) != 1L || !identical(info$table_md5, md5)) {
    stop(
      name,
      ': the cluster fit in ',
      dirname(files[1]),
      ' was made from another table',
      if (nrow(info) == 1L) paste0(' (', info$table, ', fitted ', info$fitted, ' UTC)'),
      ' than the current ',
      basename(table),
      ': fit the current table on the cluster and copy back its fit',
      call. = FALSE
    )
  }
  readRDS(files[1])
}

#' @title What a fit was made from and with
#' @param x list. The table read by [fit_model_file()].
#' @param file character. The table's file.
#' @param fit list. The fit from [fit_issa()].
#' @param start POSIXct. When the fit started.
#' @param threads integer. Cores glmmTMB was given.
#' @return data.table, one row: model, table, table_md5, fitted (start, UTC),
#'   minutes, threads, rows, animals, converged, pdHess and the R, hsaCEtool,
#'   hsaCEtool_sha, glmmTMB and TMB versions.
#' @keywords internal
#' @noRd
fit_info <- function(x, file, fit, start, threads) {
  pkg <- function(p) as.character(utils::packageVersion(p))
  data.table::data.table(
    model = x$name,
    table = basename(file),
    table_md5 = unname(tools::md5sum(file)),
    fitted = format(start, '%Y-%m-%d %H:%M:%S', tz = 'UTC'),
    minutes = round(as.numeric(difftime(Sys.time(), start, units = 'mins')), 1),
    threads = as.integer(threads),
    rows = nrow(x$data),
    animals = data.table::uniqueN(x$data$id),
    converged = fit$fit$convergence == 0,
    pdHess = isTRUE(fit$sdr$pdHess),
    R = paste(R.version$major, R.version$minor, sep = '.'),
    hsaCEtool = pkg('hsaCEtool'),
    hsaCEtool_sha = utils::packageDescription('hsaCEtool')$RemoteSha %||% NA_character_,
    glmmTMB = pkg('glmmTMB'),
    TMB = pkg('TMB')
  )
}
