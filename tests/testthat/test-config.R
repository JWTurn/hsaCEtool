test_that('merge_config combines sections and replaces lists whole', {
  x <- list(a = list(b = 1, c = 2), steps = list('x', 'y'))
  y <- list(a = list(c = 3), steps = list('z'))
  out <- merge_config(x, y)
  expect_equal(out$a, list(b = 1, c = 3))
  expect_equal(out$steps, list('z'))
})

test_that('merge_config can set a setting to NULL', {
  out <- merge_config(list(a = 1, b = 2), list(a = NULL))
  expect_true('a' %in% names(out))
  expect_null(out$a)
})

test_that('read_config combines default, project and override files', {
  dir <- withr::local_tempdir()
  yaml::write_yaml(
    list(
      locations = list(sources = list(list(type = 'file', path = 'x.rds'))),
      tracks = list(n_random = 5)
    ),
    file.path(dir, 'TEST.yaml')
  )
  writeLines('function(cfg) { cfg$tracks$min_steps <- 7; cfg }', file.path(dir, 'TEST.R'))

  cfg <- read_config('TEST', config_dir = dir)
  expect_equal(cfg$tracks$n_random, 5)
  expect_equal(cfg$tracks$min_steps, 7)
  expect_equal(cfg$tracks$rate_hours, 11) # from default.yaml
  expect_equal(cfg$project$name, 'TEST')
  # seasons: the package's table unless the project names its own
  expect_equal(
    names(season_dates(cfg$seasons, cfg$model$season_set)),
    c('winter', 'spring', 'summer', 'fall')
  )
  writeLines(
    c('set,season,start_month,start_day,end_month,end_day', 'mine,warm,5,1,9,30'),
    file.path(dir, 'seasons_TEST.csv')
  )
  yaml::write_yaml(
    list(
      locations = list(sources = list(list(type = 'file', path = 'x.rds'))),
      model = list(season_table = 'seasons_TEST.csv', season_set = 'mine')
    ),
    file.path(dir, 'TEST.yaml')
  )
  cfg <- read_config('TEST', config_dir = dir)
  expect_equal(season_dates(cfg$seasons, 'mine'), list(warm = list('05-01', '09-30')))
})

test_that('check_config reports problems in plain language', {
  dir <- withr::local_tempdir()
  yaml::write_yaml(
    list(
      project = list(crs = 'EPSG:4326'),
      locations = list(cleaning = list(steps = list('no_such_step')))
    ),
    file.path(dir, 'BAD.yaml')
  )
  err <- tryCatch(read_config('BAD', config_dir = dir), error = conditionMessage)
  expect_match(err, 'units in metres')
  expect_match(err, 'sources is empty')
  expect_match(err, 'unknown step "no_such_step"')
})

test_that('read_config needs a project name', {
  expect_error(read_config(''), 'No project chosen')
})

test_that('a complete made-up project has valid settings', {
  cfg <- test_config()
  expect_equal(cfg$project$name, 'TEST')
  expect_equal(cfg$layers$name, 'dist_paved_240')
})

test_that('a default.yaml in the project folder is not read, with a warning', {
  dir <- withr::local_tempdir()
  yaml::write_yaml(list(tracks = list(n_random = 99)), file.path(dir, 'default.yaml'))
  yaml::write_yaml(
    list(locations = list(sources = list(list(type = 'file', path = 'x.rds')))),
    file.path(dir, 'TEST.yaml')
  )
  expect_warning(cfg <- read_config('TEST', config_dir = dir), 'is not read')
  expect_equal(cfg$tracks$n_random, 30)
})

test_that('shared settings files come between the defaults and the project file', {
  dir <- withr::local_tempdir()
  shared1 <- file.path(dir, 'shared1.yaml')
  shared2 <- file.path(dir, 'shared2.yaml')
  yaml::write_yaml(
    list(project = list(crs = 'EPSG:3005'), tracks = list(n_random = 8, min_steps = 9)),
    shared1
  )
  yaml::write_yaml(list(tracks = list(n_random = 6)), shared2)
  yaml::write_yaml(
    list(
      locations = list(sources = list(list(type = 'file', path = 'x.rds'))),
      tracks = list(min_steps = 4)
    ),
    file.path(dir, 'TEST.yaml')
  )
  cfg <- read_config('TEST', config_dir = dir, shared = c(shared1, shared2))
  expect_equal(cfg$project$crs, 'EPSG:3005') # shared over the defaults
  expect_equal(cfg$tracks$n_random, 6) # later shared file wins
  expect_equal(cfg$tracks$min_steps, 4) # project file wins over shared
  expect_equal(cfg$tracks$rate_hours, 11) # still from the defaults
  expect_error(
    read_config('TEST', config_dir = dir, shared = file.path(dir, 'none.yaml')),
    'not found'
  )
})

test_that('a default.yaml read as the project file or as shared settings gives no warning', {
  dir <- withr::local_tempdir()
  yaml::write_yaml(
    list(
      locations = list(sources = list(list(type = 'file', path = 'x.rds'))),
      tracks = list(n_random = 12, min_steps = 5)
    ),
    file.path(dir, 'default.yaml')
  )
  yaml::write_yaml(list(tracks = list(min_steps = 3)), file.path(dir, 'local.yaml'))
  expect_no_warning(
    cfg <- read_config('TEST', config_dir = dir, project_file = file.path(dir, 'default.yaml'))
  )
  expect_equal(cfg$tracks$n_random, 12)
  expect_equal(cfg$tracks$min_steps, 3) # local.yaml still wins
  expect_equal(cfg$project$name, 'TEST')
  yaml::write_yaml(
    list(locations = list(sources = list(list(type = 'file', path = 'x.rds')))),
    file.path(dir, 'TEST.yaml')
  )
  expect_no_warning(
    cfg <- read_config('TEST', config_dir = dir, shared = file.path(dir, 'default.yaml'))
  )
  expect_equal(cfg$tracks$n_random, 12)
})

test_that('a key named y stays a name, not TRUE', {
  file <- withr::local_tempfile(fileext = '.yaml')
  writeLines(c('columns: {x: lon, y: lat}', 'keep: yes'), file)
  out <- read_settings_file(file)
  expect_equal(out$columns, list(x = 'lon', y = 'lat'))
  expect_true(out$keep)
})

test_that('premade locations can replace the sources', {
  dir <- withr::local_tempdir()
  yaml::write_yaml(
    list(locations = list(premade = list(path = 'clean.rds'))),
    file.path(dir, 'PRE.yaml')
  )
  expect_equal(read_config('PRE', config_dir = dir)$locations$premade$path, 'clean.rds')
  yaml::write_yaml(
    list(locations = list(premade = list(target_file = 'clean.rds'))),
    file.path(dir, 'BAD.yaml')
  )
  expect_error(read_config('BAD', config_dir = dir), 'premade: give a path or a url')
})

test_that('study_area: add needs a path or url, and is not used with study_area: source', {
  dir <- withr::local_tempdir()
  src <- list(list(type = 'file', path = 'x.rds'))
  yaml::write_yaml(
    list(locations = list(sources = src, study_area = list(add = list(path = 'r.gpkg')))),
    file.path(dir, 'OK.yaml')
  )
  expect_equal(read_config('OK', config_dir = dir)$locations$study_area$add$path, 'r.gpkg')
  yaml::write_yaml(
    list(
      locations = list(
        sources = src,
        study_area = list(source = list(path = 's.gpkg'), add = list(target_file = 'r.gpkg'))
      )
    ),
    file.path(dir, 'BAD.yaml')
  )
  err <- tryCatch(read_config('BAD', config_dir = dir), error = conditionMessage)
  expect_match(err, 'study_area: add: give one of a path, a url or a target')
  expect_match(err, 'not with study_area: source:')
  yaml::write_yaml(
    list(locations = list(sources = src, study_area = list(add = list(target = 'herd ranges')))),
    file.path(dir, 'BAD2.yaml')
  )
  expect_error(read_config('BAD2', config_dir = dir), 'target must be the name of one target')
  yaml::write_yaml(
    list(
      locations = list(sources = src, study_area = list(add = list(target = 'r', path = 'r.gpkg')))
    ),
    file.path(dir, 'BAD3.yaml')
  )
  expect_error(read_config('BAD3', config_dir = dir), 'give one of a path, a url or a target')
})

test_that('check_config: species layers need VRI releases, a crosswalk and regrowth years', {
  cfg <- test_config()
  sp <- data.table::copy(cfg$layers)
  sp[, `:=`(name = 'fir', build = 'species_share', class = NA_character_)]
  cfg$layers <- sp
  cfg$landscape$regrowth$regen_cover_pct <- 15
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(err, 'species: source: vri')
  expect_match(err, 'species: crosswalk')
  expect_match(err, 'vri: releases')
  expect_match(err, 'need a class \\(model species\\): fir')
  expect_match(err, 'no entry for regen_cover_pct 15')
})

test_that('check_config: harvest class layers need species layers and a known class', {
  cfg <- test_config()
  hc <- data.table::copy(cfg$layers)
  hc[, `:=`(name = 'cut', build = 'harvest_class', class = 'old')]
  cfg$layers <- hc
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(err, 'add a species row')
  expect_match(err, 'need class regen, regrown, regen_last or regrown_last: cut')
})

test_that('check_config: coarser species layers must be whole multiples of the finest', {
  cfg <- test_config()
  cfg$landscape$template$factors <- list(3, 40, 45, 160)
  sp <- data.table::data.table(
    name = paste0('share_fir_', c(90, 1200, 1350, 4800)),
    resolution = c(90L, 1200L, 1350L, 4800L),
    build = 'species_share',
    class = 'Abie_las'
  )
  cfg$layers <- data.table::rbindlist(list(cfg$layers, sp), fill = TRUE)
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(
    err,
    'species layers at 1200, 4800 m are not whole multiples of the finest species layer \\(90 m\\)'
  )
  expect_no_match(err, 'landcover layers at|forest_age layers at')
  # whole multiples pass this check
  cfg$layers <- cfg$layers[!resolution %in% c(1200L, 4800L)]
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_no_match(err, 'not whole multiples')
})

test_that('check_config: fire severity layers need CanLaBS sources and moderate below high', {
  cfg <- test_config()
  res <- cfg$landscape$template$base_res * unlist(cfg$landscape$template$factors)[1]
  sev <- data.table::data.table(
    name = c('sev_d', 'sev_h'),
    resolution = res,
    build = c('severity_dnbr', 'severity_high'),
    first_year = 2016L,
    last_year = c(2018L, 2030L)
  )
  cfg$layers <- data.table::rbindlist(list(cfg$layers, sev), fill = TRUE)
  check <- function(cfg) {
    tryCatch(
      {
        check_config(cfg)
        ''
      },
      error = conditionMessage
    )
  }
  expect_no_match(check(cfg), 'fire_severity: (dnbr|fire_year) needs')
  expect_match(check(cfg), 'fire severity layers go to 2024 only.*sev_h')
  cfg$layers[name == 'sev_h', last_year := 2018L]
  expect_no_match(check(cfg), 'fire_severity')
  # a path instead of a url is fine; neither is not
  cfg$landscape$fire_severity$dnbr <- list(path = 'canlabs.tif')
  expect_no_match(check(cfg), 'fire_severity')
  cfg$landscape$fire_severity$fire_year <- list()
  expect_match(check(cfg), 'fire_severity: fire_year needs a url or a path')
  cfg$landscape$fire_severity$fire_year <- list(path = 'year.tif')
  cfg$landscape$fire_severity$moderate <- 700
  expect_match(check(cfg), 'moderate below high')
  cfg$landscape$fire_severity$first_year <- NULL
  expect_match(check(cfg), 'first_year must be a year')
})

test_that('check_config: a window set to null or 0 turns off a default window', {
  cfg <- test_config()
  lc <- data.table::data.table(name = 'prop_water_240', resolution = 240L, build = 'landcover')
  lc[, class := 'water']
  cfg$layers <- data.table::rbindlist(list(cfg$layers, lc), fill = TRUE)
  cfg$landscape$landcover$window_m <- list('240' = 500, '90' = 450)
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(err, 'landcover: window_m has resolutions without a template: 90')
  # a project sets null over a default window at a resolution it has no grid for
  cfg$landscape$landcover$window_m <- merge_config(
    list('90' = 450),
    list('240' = 500, '90' = NULL)
  )
  expect_true('90' %in% names(cfg$landscape$landcover$window_m))
  expect_no_error(check_config(cfg))
  expect_equal(window_resolutions(list('240' = 500, '90' = NULL, '45' = 0)), '240')
})

test_that('check_config: harvest and fire year layers nest by year_from', {
  cfg <- test_config()
  cfg$landscape$template$factors <- list(3, 45, 165)
  yl <- data.table::data.table(
    name = paste0(rep(c('harv_', 'fire_'), each = 3), c(90, 1350, 4950)),
    resolution = rep(c(90L, 1350L, 4950L), 2),
    build = rep(c('harvest_year', 'fire_year'), each = 3)
  )
  cfg$layers <- data.table::rbindlist(list(cfg$layers[0], yl), fill = TRUE)
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(err, 'harvest_year layers at 4950 m are not whole multiples of the next finer')
  expect_match(err, 'fire_year layers at 4950 m')
  cfg$landscape$harvest$year_from <- 'finest'
  cfg$landscape$fire$year_from <- 'finest'
  err <- tryCatch(check_config(cfg), error = function(e) conditionMessage(e))
  expect_no_match(if (is.character(err)) err else '', '_year layers at')
  cfg$landscape$fire$year_from <- 'coarsest'
  expect_error(check_config(cfg), 'fire: year_from must be')
})

test_that('check_config: distance layers must be whole multiples of their finest', {
  cfg <- test_config()
  cfg$landscape$template$factors <- list(3, 45, 165)
  dl <- data.table::data.table(
    name = c('fd_1350', 'fd_4950'),
    resolution = c(1350L, 4950L),
    build = 'fire_dist',
    class = '2'
  )
  cfg$layers <- data.table::rbindlist(list(cfg$layers[0], dl), fill = TRUE)
  expect_error(check_config(cfg), 'fire_dist 2 layers at 4950 m are not whole multiples')
})

test_that('year means from the finest resolution need only multiples of it', {
  base <- 30
  mk <- function(res) {
    terra::rast(
      nrows = 3 * 165 / (res / 90),
      ncols = 3 * 165 / (res / 90),
      xmin = 0,
      xmax = 3 * 165 * 30,
      ymin = 0,
      ymax = 3 * 165 * 30,
      vals = 1
    )
  }
  coarse <- lapply(c(90, 1350, 4950), function(res) {
    list(res = res, f = res / base, id = paste0('c', res), rast = mk(res))
  })
  # two 30 m cells in different 90 m cells of the same 1350 and 4950 m cells
  h <- data.table::data.table(
    cell = 1:2,
    year = c(2000L, 2010L),
    c90 = c(1, 2),
    c1350 = 1,
    c4950 = 1
  )
  h <- rbind(h, data.table::data.table(cell = 3L, year = 2004L, c90 = 2, c1350 = 1, c4950 = 1))
  expect_error(harvest_year_means(h, coarse), '4950 m is not a whole multiple of 1350 m')
  out <- harvest_year_means(h, coarse, 'finest')
  # 90 m means 2000 and 2007; 1350 and 4950 m both the mean of those 90 m cells
  expect_equal(out[['90']]$v, c(2000, 2007))
  expect_equal(out[['1350']]$v, 2003.5)
  expect_equal(out[['4950']]$v, 2003.5)
})

test_that('check_config: forest age from VRI needs releases and a fallback with a url', {
  cfg <- test_config()
  res <- cfg$landscape$template$base_res * unlist(cfg$landscape$template$factors)[1]
  age <- data.table::data.table(name = 'age', resolution = res, build = 'forest_age')
  cfg$layers <- data.table::rbindlist(list(cfg$layers, age), fill = TRUE)
  cfg$landscape$forest_age$source <- 'vri'
  cfg$landscape$forest_age$vri <- list(fallback = 'scanfi')
  cfg$landscape$species$vri$releases <- list()
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(err, 'source: vri needs landscape: species: vri: releases')
  expect_no_match(err, 'vri needs a url and years')
  cfg$landscape$species$vri$releases <- list(list(year = 2016, url = 'x'))
  cfg$landscape$forest_age$scanfi$url <- ''
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(err, 'forest_age: scanfi needs a url and years')
})

test_that('check_config: events: stand_replacing needs its records', {
  cfg <- test_config()
  cfg$landscape$events$stand_replacing <- list(no_outline = TRUE)
  err <- tryCatch(check_config(cfg), error = conditionMessage)
  expect_match(err, 'precanlad is needed')
  expect_match(err, 'needs canlad, ntems or both')
  expect_match(err, 'no_outline: true needs landscape: fire: no_outline')
  cfg$landscape$events$stand_replacing <- list(
    precanlad = list(type_url = 'a', year_url = 'b'),
    ntems = list(url = 'c', first_year = 1985, last_year = 2022)
  )
  err <- tryCatch(
    {
      check_config(cfg)
      ''
    },
    error = conditionMessage
  )
  expect_no_match(err, 'stand_replacing')
})
