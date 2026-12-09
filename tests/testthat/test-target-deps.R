## Targets that read big files depend only on the settings of the source they read, so a
## change to a matching rule (within_years, check_from, unburned_dnbr) does not re-read them.

deps_of <- function(t) {
  t <- Filter(Negate(is.null), unlist(t, recursive = TRUE))
  stats::setNames(
    purrr::map(t, function(x) all.names(x$command$expr)),
    purrr::map_chr(t, function(x) x$settings$name)
  )
}

test_that('stand-replacing readers do not depend on the matching rules', {
  sr <- list(
    check_from = 1965,
    precanlad = list(type_url = 'a', year_url = 'b', code = 2, within_years = 1, alone = TRUE),
    canlad = list(url = 'c', code = 1, first_year = 1985, last_year = 2024, years_after = 1),
    ntems = list(url = 'd', first_year = 1985, last_year = 2022, within_years = 1)
  )
  d <- deps_of(targets_events(TRUE, list(stand_replacing = sr)))
  readers <- c(
    'events_canlad_years',
    'events_canlad_file',
    'events_canlad',
    'events_ntems',
    'events_precanlad_files',
    'events_precanlad'
  )
  for (r in readers) {
    expect_false('cfg_stand_replacing' %in% d[[r]], info = r)
  }
  expect_true('cfg_stand_replacing' %in% d[['events_fire']])
  expect_equal(
    reading_settings(sr$precanlad),
    list(type_url = 'a', year_url = 'b', code = 2)
  )
  expect_equal(names(reading_settings(sr$canlad)), c('url', 'code', 'first_year', 'last_year'))
})

test_that('fire readers do not depend on the whole fire settings', {
  rows <- data.table::data.table(
    name = 'fire_90',
    build = 'fire_year',
    class = NA_character_,
    resolution = 90,
    first_year = 2017L,
    last_year = 2022L,
    yearly = TRUE
  )
  fcfg <- list(
    nbac = list(url = 'a'),
    nfdb = list(url = 'b'),
    recent_years = 2,
    unburned_dnbr = 105,
    no_outline = list(within_years = 1, canlad = list(url = 'c'), ntems = list(url = 'd'))
  )
  d <- deps_of(targets_fire(rows, fcfg))
  for (r in c(
    'fire_canlad_years',
    'fire_canlad_parts',
    'fire_ntems',
    'fire_no_outline',
    'fire_history_parts'
  )) {
    expect_false('cfg_fire' %in% d[[r]], info = r)
  }
  expect_true('cfg_fire_no_outline_within' %in% d[['fire_no_outline']])
})

test_that('forest age maps depend only on their own source settings', {
  rows <- data.table::data.table(
    name = 'age_90',
    build = 'forest_age',
    class = NA_character_,
    resolution = 90,
    first_year = 2017L,
    last_year = 2022L,
    yearly = TRUE
  )
  scanfi <- list(url = 'a_{year}', years = c(2015, 2020))
  rel <- data.table::data.table(year = c(2016, 2025), asof = c(2016, 2025))
  for (acfg in list(
    list(source = 'scanfi', scanfi = scanfi),
    list(source = 'vri', vri = list(fallback = 'scanfi'), scanfi = scanfi)
  )) {
    d <- deps_of(targets_forest_age(rows, acfg, releases = rel))
    for (r in c('forest_age_map_years', 'forest_age_map_file', 'forest_age_maps')) {
      expect_false('cfg_forest_age' %in% d[[r]], info = paste(acfg$source, r))
      expect_true('cfg_forest_age_map' %in% d[[r]], info = paste(acfg$source, r))
    }
  }
})
