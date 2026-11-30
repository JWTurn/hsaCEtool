# BC cutblock harvest source, with small made-up cutblocks (no download)

# Made-up cutblocks in EPSG:3005 on a 30 m template in EPSG:3154: two blocks in
# 2010 that overlap, one in 2015, one with no year
toy_cutblocks <- function() {
  sq <- function(x0, y0, w) {
    sf::st_polygon(list(rbind(
      c(x0, y0),
      c(x0 + w, y0),
      c(x0 + w, y0 + w),
      c(x0, y0 + w),
      c(x0, y0)
    )))
  }
  g <- sf::st_sfc(
    sq(500100, 6700100, 90),
    sq(500160, 6700100, 90),
    sq(500400, 6700400, 60),
    sq(500700, 6700700, 60),
    crs = 'EPSG:3154'
  )
  sf::st_sf(
    HARVEST_START_YEAR_CALENDAR = c(2010, 2010, 2015, NA),
    PERCENT_PARTIAL_CUT = c(0, 20, 0, 0),
    OTHER = c('a', 'b', 'c', 'd'),
    geometry = sf::st_transform(g, 3005)
  )
}
toy_template <- function(dir) {
  r <- terra::rast(
    xmin = 500000,
    xmax = 501000,
    ymin = 6700000,
    ymax = 6701000,
    res = 10,
    crs = 'EPSG:3154',
    vals = 1
  )
  r <- terra::aggregate(r, 3) # 30 m cells; edges are not on 30 m multiples on purpose
  f <- file.path(dir, 'template.tif')
  terra::writeRaster(r, f)
  f
}

test_that('prep_cutblock_polygons keeps blocks with a year, in the project system', {
  dir <- withr::local_tempdir()
  out <- prep_cutblock_polygons(toy_cutblocks(), 'EPSG:3154', file.path(dir, 'cb.gpkg'))
  x <- sf::st_read(out, layer = 'harvest', quiet = TRUE)
  expect_equal(sort(x$year), c(2010L, 2010L, 2015L))
  expect_true('PERCENT_PARTIAL_CUT' %in% names(x))
  expect_false('OTHER' %in% names(x))
  expect_true(sf::st_crs(x) == sf::st_crs('EPSG:3154'))
  expect_equal(cutblock_years(out), c(2010L, 2015L))
  expect_error(
    prep_cutblock_polygons(toy_cutblocks(), 'EPSG:3154', file.path(dir, 'x.gpkg'), 'NOPE'),
    'NOPE'
  )
})

test_that('cutblock_cells gives each harvested cell once per year, by cell centre', {
  dir <- withr::local_tempdir()
  tf <- toy_template(dir)
  blocks <- prep_cutblock_polygons(toy_cutblocks(), 'EPSG:3154', file.path(dir, 'cb.gpkg'))
  tr <- terra::rast(tf)
  h10 <- cutblock_cells(blocks, 2010, tf)
  expect_equal(unique(h10$year), 2010L)
  expect_equal(anyDuplicated(h10$cell), 0L) # overlapping blocks: one row per cell
  # cell centres inside either 2010 block (x 500100-500250, y 6700100-6700190)
  xy <- terra::xyFromCell(tr, seq_len(terra::ncell(tr)))
  inside <- which(
    xy[, 1] > 500100 & xy[, 1] < 500250 & xy[, 2] > 6700100 & xy[, 2] < 6700190
  )
  expect_setequal(h10$cell, inside)
  h15 <- cutblock_cells(blocks, 2015, tf)
  expect_equal(nrow(h15), 4) # 60 m block = 2 x 2 cells
  expect_equal(nrow(cutblock_cells(blocks, 1999, tf)), 0)
})

test_that('targets_harvest: CanLaD by default, with its targets unchanged', {
  built <- data.table::data.table(build = character(), class = character())
  nm <- function(x) purrr::map_chr(x, function(t) t$settings$name)
  canlad <- nm(targets_harvest(built, need_history = TRUE))
  expect_equal(
    canlad,
    c(
      'canlad_years',
      'canlad_annual_file',
      'harvest_annual',
      'canlad_old_files',
      'harvest_old',
      'harvest_history'
    )
  )
  bc <- nm(targets_harvest(built, need_history = TRUE, source = 'bc_cutblocks'))
  expect_equal(
    bc,
    c(
      'harvest_bc_modified',
      'harvest_bc_blocks',
      'harvest_bc_years',
      'harvest_bc_parts',
      'harvest_history'
    )
  )
  expect_error(targets_harvest(built, need_history = TRUE, source = 'nope'))
})

test_that('cfg_harvest leaves out the harvest source and BC cutblock settings', {
  cfg <- test_config()
  tg <- targets_config(cfg)
  get <- function(name) {
    t <- tg[[which(purrr::map_chr(tg, function(t) t$settings$name) == name)]]
    eval(t$command$expr[[1]], list(cfg = cfg))
  }
  h <- get('cfg_harvest')
  expect_false(any(c('source', 'bc_cutblocks') %in% names(h)))
  expect_true(all(c('recent_years', 'canlad_annual', 'canlad_old') %in% names(h)))
  expect_equal(cfg$landscape$harvest$source, 'canlad')
  expect_match(get('cfg_harvest_bc')$url, 'b1b647a6-f271-42e0-9cd0-89ec24bce9f7')
})
