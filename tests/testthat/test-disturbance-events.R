# Disturbance events per cell, with a small made-up history

# cell 1: harvest 1990, fire 2010, harvest 2011 (salvage?), fire 2020
# cell 2: fire and harvest the same year (2005)
# cell 3: harvest 2000 only; cell 4: fire 2015 only
toy_events <- function(salvage_years = NULL) {
  harvest <- data.table::data.table(cell = c(1, 1, 2, 3), year = c(1990L, 2011L, 2005L, 2000L))
  fire <- data.table::data.table(cell = c(1, 1, 2, 4), year = c(2010L, 2020L, 2005L, 2015L))
  disturbance_events(harvest, fire, salvage_years)
}

test_that('disturbance_events keeps every event, fire before harvest in a year', {
  ev <- toy_events()
  expect_equal(nrow(ev), 8)
  expect_equal(as.character(ev[cell == 2, type]), c('fire', 'harvest'))
  expect_false(any(ev$salvage))
  expect_equal(data.table::key(ev), c('cell', 'year', 'type'))
})

test_that('salvage_years marks harvests soon after a fire, keeping the rows', {
  ev <- toy_events(1)
  expect_equal(nrow(ev), 8)
  expect_equal(
    ev[salvage == TRUE, .(cell, year)],
    data.table::data.table(cell = c(1, 2), year = c(2011L, 2005L))
  )
  expect_equal(nrow(toy_events(0)[salvage == TRUE]), 1) # same year only: cell 2
  expect_error(toy_events(-1), 'salvage_years')
})

test_that('last_event gives the latest event and its type', {
  le <- last_event(toy_events(), 2012)
  expect_equal(le$cell, c(1, 2, 3))
  expect_equal(le$year, c(2011L, 2005L, 2000L))
  expect_equal(as.character(le$type), c('harvest', 'harvest', 'harvest'))
  expect_false(any(le$salvaged))
  # with salvage, the fire is the last event and is marked salvaged
  le <- last_event(toy_events(1), 2012)
  expect_equal(le$year, c(2010L, 2005L, 2000L))
  expect_equal(as.character(le$type), c('fire', 'fire', 'harvest'))
  expect_equal(le$salvaged, c(TRUE, TRUE, FALSE))
  # not yet salvaged in 2010
  expect_false(last_event(toy_events(1), 2010)[cell == 1, salvaged])
  expect_equal(nrow(last_event(toy_events(), 1980)), 0)
})

test_that('next_event gives the first event after a year, skipping salvage', {
  ne <- next_event(toy_events(), 2010)
  expect_equal(ne$cell, c(1, 4))
  expect_equal(ne$year, c(2011L, 2015L))
  ne <- next_event(toy_events(1), 2010)
  expect_equal(ne$year, c(2020L, 2015L))
  expect_equal(as.character(ne$type), c('fire', 'fire'))
  expect_equal(nrow(next_event(toy_events(), 2020)), 0)
})

test_that('stand_replacing_fires keeps outlines a satellite record confirms', {
  outline <- data.table::data.table(
    cell = c(1, 2, 3, 4, 5, 6, 7, 8),
    year = c(1940L, 1960L, 1970L, 1990L, 1990L, 1995L, 2000L, 2024L)
  )
  # cell 2: Pre-CanLaD a year later (kept); cell 3: Pre-CanLaD 3 years off (outline
  # dropped, Pre-CanLaD's own fire counts)
  precanlad <- data.table::data.table(cell = c(2, 3, 9), year = c(1961L, 1973L, 1955L))
  # cell 4: CanLaD the next year (kept); cell 5: CanLaD the year before (not by CanLaD)
  canlad <- data.table::data.table(cell = c(4, 5, 8), year = c(1991L, 1989L, 2024L))
  # cell 6: NTEMS the year before (kept); cell 7: no record (dropped)
  ntems <- data.table::data.table(cell = 6, year = 1994L)
  nool <- data.table::data.table(cell = 10, year = 2005L)
  x <- stand_replacing_fires(outline, canlad, ntems, precanlad, nool)
  # cell 1 before 1950 kept as is; cells 3 and 9: Pre-CanLaD fire with no outline within a
  # year; cell 8 by CanLaD only (after NTEMS); cell 10 has no outline
  expect_equal(x$cell, c(1, 2, 3, 4, 6, 8, 9, 10))
  expect_equal(x$year, c(1940L, 1960L, 1973L, 1990L, 1995L, 2024L, 1955L, 2005L))
  expect_equal(data.table::key(x), c('cell', 'year'))
  # Pre-CanLaD fire matching an outline is not added again; without alone, 3 and 9 drop
  y <- stand_replacing_fires(outline, canlad, ntems, precanlad, precanlad_alone = FALSE)
  expect_equal(y$cell, c(1, 2, 4, 6, 8))
  # no records at all: only the fires before check_from
  expect_equal(stand_replacing_fires(outline)$cell, 1)
})

test_that('targets_events: stand_replacing makes the confirmed fires the table fires', {
  nm <- function(t) vapply(t, function(x) x$settings$name, '')
  cmd <- function(t, name) {
    paste(
      deparse(purrr::keep(t, function(x) x$settings$name == name)[[1]]$command$expr),
      collapse = ''
    )
  }
  plain <- targets_events(TRUE, list(salvage_years = NULL))
  expect_equal(nm(plain), c('cfg_regrowth', 'cfg_events', 'disturb_events'))
  expect_match(cmd(plain, 'disturb_events'), 'fire_history')
  sr <- list(
    precanlad = list(type_url = 'a', year_url = 'b'),
    canlad = list(url = 'c', first_year = 1985, last_year = 2024),
    no_outline = TRUE
  )
  t <- targets_events(TRUE, list(stand_replacing = sr))
  expect_match(cmd(t, 'disturb_events'), 'events_fire')
  expect_true(all(
    c('events_fire_outline', 'events_canlad', 'events_precanlad', 'events_fire') %in% nm(t)
  ))
  expect_false('events_ntems' %in% nm(t))
  f <- cmd(t, 'events_fire')
  expect_match(f, 'fire_no_outline', fixed = TRUE)
  expect_match(f, 'ntems = NULL', fixed = TRUE)
})
