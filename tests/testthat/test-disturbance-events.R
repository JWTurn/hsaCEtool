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
