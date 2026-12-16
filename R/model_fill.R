# === Fill rules for maps ----------------------------------------------------------
# The model tables fill some missing covariates before fitting: time since
# disturbance gets the layer's `ts_nodata` where there was none (extraction),
# and covariates in a model's `na_fill` get their value, with a 0/1 column
# `<name>_na` (build_model_data()). The layer stacks for maps (model land) leave
# those cells missing, so code that maps a model (e.g. caribou_SSUD) must fill
# them the same way. These rules go in the model's zip as `<name>_fill.csv`.

#' @title What the model tables fill where a covariate is missing
#' @description One row per covariate the model tables fill, in the order they
#'   are filled:
#'   - time since disturbance (e.g. `ts_fire_90_end`, for a layer with
#'     `time_since` in the layer table): the layer's `ts_nodata` where there was
#'     no disturbance (or one after the year). Left out when `ts_nodata` is
#'     blank, as the model tables leave those values missing;
#'   - covariates in `na_fill` (e.g. `{forest_age_90_end: 180}`): the value
#'     given, and a 0/1 column `<name>_na` that is 1 where it was filled.
#' @param formula character. The model's formula.
#' @param na_fill named list or NULL. The model's `na_fill:`.
#' @param index data.table from [make_layer_index()].
#' @return data.table: `covariate` (as in the formula), `layer` (its name in the
#'   layer stacks, [make_model_land()]: without `_start` or `_end`), `value`,
#'   `indicator` (the 0/1 column, as in the formula; NA if none) and `source`
#'   (`ts_nodata` or `na_fill`). No rows if the model fills nothing.
#' @author Julie W. Turner
#' @export
model_fill_table <- function(formula, na_fill = NULL, index) {
  vars <- all.vars(model_formula(formula))
  cov <- unique(vars[grepl('_(start|end)$', vars)])
  base <- sub('_(start|end)$', '', cov)
  ts_layers <- index[time_since %in% TRUE & !is.na(ts_nodata)]
  src <- sub('^ts_', '', base)
  is_ts <- startsWith(base, 'ts_') & !base %in% index$name & src %in% ts_layers$name
  ts <- data.table::data.table(
    covariate = cov[is_ts],
    layer = base[is_ts],
    value = as.numeric(ts_layers$ts_nodata[match(src[is_ts], ts_layers$name)]),
    indicator = rep(NA_character_, sum(is_ts)),
    source = rep('ts_nodata', sum(is_ts))
  )
  fill <- na_fill %||% list()
  nm <- names(fill) %||% character()
  nf <- data.table::data.table(
    covariate = nm,
    layer = sub('_(start|end)$', '', nm),
    value = as.numeric(unlist(fill, use.names = FALSE)),
    indicator = paste0(nm, rep('_na', length(nm))),
    source = rep('na_fill', length(nm))
  )
  rbind(ts, nf)
}

#' @title Save a model's fill rules
#' @description Writes [model_fill_table()] as `<name>_fill.csv`, which
#'   [upload_models()] puts in the model's zip of coefficient tables, so code
#'   that maps the model fills missing cells as the model tables did.
#' @param fill data.table from [model_fill_table()].
#' @param name character. The model's name (its key under `model: models:`).
#' @param out_dir character. Folder to write to.
#' @return character. The file written.
#' @author Julie W. Turner
#' @export
write_model_fill <- function(fill, name, out_dir) {
  reproducible::checkPath(out_dir, create = TRUE)
  file <- file.path(out_dir, paste0(name, '_fill.csv'))
  data.table::fwrite(fill, file)
  file
}
