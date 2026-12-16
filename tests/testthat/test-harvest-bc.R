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

test_that('prep_cutblock_polygons matches kept columns whatever their case', {
  dir <- withr::local_tempdir()
  x <- toy_cutblocks()
  x$Data_Source <- 'RESULTS'
  out <- prep_cutblock_polygons(x, 'EPSG:3154', file.path(dir, 'cb.gpkg'))
  y <- sf::st_read(out, layer = 'harvest', quiet = TRUE)
  expect_equal(unique(y$DATA_SOURCE), 'RESULTS')
  expect_false('Data_Source' %in% names(y))
})

test_that('read_bc_cutblocks_file reads a zipped file over the template, from the cache', {
  dir <- withr::local_tempdir()
  tf <- toy_template(dir)
  # a far-away block, outside the template, is left out
  far <- sf::st_sf(
    HARVEST_START_YEAR_CALENDAR = 2001,
    PERCENT_PARTIAL_CUT = 0,
    OTHER = 'z',
    geometry = sf::st_transform(
      sf::st_sfc(
        sf::st_polygon(list(rbind(
          c(600000, 6800000),
          c(600060, 6800000),
          c(600060, 6800060),
          c(600000, 6800060),
          c(600000, 6800000)
        ))),
        crs = 'EPSG:3154'
      ),
      3005
    )
  )
  blocks <- rbind(toy_cutblocks(), far)
  src_dir <- file.path(dir, 'src')
  dir.create(src_dir)
  gpkg <- file.path(src_dir, 'all_bc.gpkg')
  sf::st_write(blocks, gpkg, layer = 'blocks', quiet = TRUE)
  sf::st_write(blocks[1, ], gpkg, layer = 'other', quiet = TRUE)
  zip <- file.path(dir, 'all_bc.zip')
  withr::with_dir(src_dir, utils::zip(zip, 'all_bc.gpkg', flags = '-q'))

  expect_error(
    read_bc_cutblocks_file(zip, tf, 'EPSG:3154', file.path(dir, 'cb.gpkg'), cache = dir),
    'name one with layer'
  )
  out <- read_bc_cutblocks_file(
    zip,
    tf,
    'EPSG:3154',
    file.path(dir, 'cb.gpkg'),
    layer = 'blocks',
    cache = dir
  )
  x <- sf::st_read(out, layer = 'harvest', quiet = TRUE)
  expect_equal(sort(x$year), c(2010L, 2010L, 2015L))
  # a web address is read from the cache when a file of the same name is there (no download)
  cache <- file.path(dir, 'cache')
  dir.create(cache)
  file.copy(zip, file.path(cache, 'all_bc.zip'))
  out2 <- read_bc_cutblocks_file(
    'https://example.invalid/data/all_bc.zip',
    tf,
    'EPSG:3154',
    file.path(dir, 'cb2.gpkg'),
    layer = 'blocks',
    cache = cache
  )
  expect_equal(nrow(sf::st_read(out2, layer = 'harvest', quiet = TRUE)), 3)
})

test_that('bc_cutblocks_from_file tells a file from a catalogue record', {
  expect_false(bc_cutblocks_from_file(list(
    url = 'https://catalogue.data.gov.bc.ca/dataset/b1b647a6-f271-42e0-9cd0-89ec24bce9f7'
  )))
  expect_true(bc_cutblocks_from_file(list(url = 'https://x/Cut_Block_all_BC.zip')))
  expect_true(bc_cutblocks_from_file(list(path = 'local/cutblocks.gdb')))
  expect_false(bc_cutblocks_from_file(NULL))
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
  bc_file <- nm(targets_harvest(
    built,
    need_history = TRUE,
    source = 'bc_cutblocks',
    bc_from_file = TRUE
  ))
  expect_equal(
    bc_file,
    c('harvest_bc_blocks', 'harvest_bc_years', 'harvest_bc_parts', 'harvest_history')
  )
  expect_error(targets_harvest(built, need_history = TRUE, source = 'nope'))
  # harvest classes are built with the species layers, not here
  hc <- data.table::data.table(build = 'harvest_class_cell', class = 'regen')
  expect_equal(targets_harvest(hc), list())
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
