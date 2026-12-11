# Road builder, with made-up lines and strips on a small 30 m grid (EPSG:3005)

write_features <- function(geoms, attrs, file) {
  x <- sf::st_sf(attrs, geometry = sf::st_sfc(geoms, crs = 3005))
  sf::st_write(x, file, layer = 'disturbance', quiet = TRUE)
  file
}

test_that('roads: lines dated by strips, unmatched kept by evidence, strips with no line added', {
  skip_if_not_installed('centerline')
  dir <- withr::local_tempdir()
  # 3 x 3 km grid
  tmpl <- terra::rast(terra::ext(0, 3000, 0, 3000), resolution = 30, crs = 'EPSG:3005')
  terra::values(tmpl) <- 1
  tf <- file.path(dir, 'template.tif')
  terra::writeRaster(tmpl, tf)
  ln <- function(m) sf::st_linestring(m)
  rect <- function(x0, y0, x1, y1) {
    sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
  }
  # line A along y = 500, 2 km long; strips: x 0-1000 built 1990, x 1000-2000 built 2005
  # line B (Road Atlas, own year 2010) and line C (tenure permit) far from any strip
  # a strip from 2000 at x = 2700 with no line
  lines <- write_features(
    list(
      ln(rbind(c(100, 500), c(2000, 500))),
      ln(rbind(c(100, 1500), c(1500, 1500))),
      ln(rbind(c(100, 2500), c(1500, 2500))),
      ln(rbind(c(100, 2800), c(400, 2800)))
    ),
    data.frame(
      category = c('road', 'road', 'road', 'lfother'),
      subtype = NA_character_,
      year = c(NA, 2010L, 2012L, NA),
      file = 'bc.gdb',
      SRC = c('DRA', 'DRA', 'FTEN', 'DRA')
    ),
    file.path(dir, 'lines.gpkg')
  )
  strips <- write_features(
    list(
      rect(100, 450, 1000, 550),
      rect(1000, 450, 2000, 550),
      rect(2650, 200, 2750, 1800),
      rect(2000, 2000, 2100, 2100) # an lfother strip: not used
    ),
    data.frame(
      category = c('road', 'road', 'road', 'lfother'),
      subtype = NA_character_,
      year = c(1990L, 2005L, 2000L, 1995L),
      file = 'chip.gpkg'
    ),
    file.path(dir, 'strips.gpkg')
  )
  rb <- list(
    category = 'road',
    piece_m = 50,
    match_m = 100,
    unmatched_keep = list(list(where = list(SRC = 'DRA'), how = 'unmatched_dra')),
    min_strip_cells = 10
  )
  out <- build_roads(lines, strips, tf, rb, file.path(dir, 'roads.gpkg'))
  x <- sf::st_read(out, layer = 'disturbance', quiet = TRUE)
  expect_setequal(unique(x$how), c('strip_year', 'unmatched_dra', 'strip_only'))
  expect_true(all(x$category == 'road'))
  # line A: years follow the strips along it
  a <- x[x$how == 'strip_year', ]
  mid_x <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(a)))[, 1]
  expect_true(all(a$year[mid_x < 900] == 1990))
  expect_true(all(a$year[mid_x > 1100] == 2005))
  # line B kept with its own year; line C (permit only) and the lfother line left out
  b <- x[x$how == 'unmatched_dra', ]
  expect_equal(unique(b$year), 2010L)
  expect_equal(sum(as.numeric(sf::st_length(b))), 1400, tolerance = 1)
  yc <- sf::st_coordinates(x)[, 'Y']
  expect_false(any(abs(yc - 2500) < 1))
  expect_false(any(abs(yc - 2800) < 1))
  # the strip with no line: a centreline from 2000, about 1.6 km long
  s <- x[x$how == 'strip_only', ]
  expect_equal(unique(s$year), 2000L)
  expect_gt(sum(as.numeric(sf::st_length(s))), 1400)
  sm <- sf::st_read(out, layer = 'summary', quiet = TRUE)
  expect_setequal(sm$how, c('strip_year', 'unmatched_dra', 'strip_only'))
})

test_that('roads: pieces of about the same length cover each line', {
  g <- sf::st_sfc(
    sf::st_linestring(rbind(c(0, 0), c(130, 0))),
    sf::st_linestring(rbind(c(0, 10), c(20, 10))),
    crs = 3005
  )
  p <- line_pieces(g, 50)
  expect_equal(p$table[line == 1, .N], 3L)
  expect_equal(p$table[line == 2, .N], 1L)
  expect_equal(sum(terra::perim(p$geom)), 150, tolerance = 1e-6)
})

test_that('roads: the road layers use the built roads, other categories every source', {
  built <- data.table::data.table(
    build = c('disturb_dist', 'disturb_dist'),
    class = c('road', 'lfother'),
    resolution = 90L
  )
  src <- function(f) list(url = paste0('https://example.org/', f), files = list(list(file = f)))
  dcfg <- list(
    sources = list(bc = src('bc.gpkg'), chip = src('chip.gpkg'), other = src('other.gpkg')),
    road_builder = list(lines = 'bc', strips = list('chip'), piece_m = 50)
  )
  tl <- unlist(targets_disturbance(built, dcfg), recursive = TRUE)
  cmd <- function(nm) {
    t <- Filter(function(x) identical(x$settings$name, nm), tl)[[1]]
    all.names(t$command$expr)
  }
  rb <- cmd('disturb_road_builder')
  expect_true(all(c('build_roads', 'disturb_features_bc', 'disturb_features_chip') %in% rb))
  road <- cmd('disturb_history_road')
  expect_true('disturb_road_builder' %in% road)
  expect_true('disturb_features_other' %in% road)
  expect_false(any(c('disturb_features_bc', 'disturb_features_chip') %in% road))
  lf <- cmd('disturb_history_lfother')
  expect_false('disturb_road_builder' %in% lf)
  expect_true(all(paste0('disturb_features_', c('bc', 'chip', 'other')) %in% lf))
  # without a road builder nothing changes
  dcfg$road_builder <- NULL
  tl <- unlist(targets_disturbance(built, dcfg), recursive = TRUE)
  expect_false(any(vapply(
    tl,
    function(x) identical(x$settings$name, 'disturb_road_builder'),
    TRUE
  )))
  # a source that does not exist
  dcfg$road_builder <- list(lines = 'bc', strips = list('cws'))
  expect_error(targets_disturbance(built, dcfg), 'not sources: cws')
})

test_that('roads: short dead-end branches are trimmed, keeping a through line', {
  ln <- function(...) sf::st_linestring(rbind(...))
  g <- sf::st_sfc(
    # a road with a 50 m spur
    ln(c(0, 0), c(1000, 0)),
    ln(c(500, 0), c(500, 50)),
    # a cross of four arms of 90-100 m
    ln(c(0, 500), c(100, 500)),
    ln(c(100, 500), c(200, 500)),
    ln(c(100, 400), c(100, 500)),
    ln(c(100, 500), c(100, 590)),
    # an 80 m line on its own
    ln(c(0, 900), c(80, 900)),
    crs = 3005
  )
  p <- prune_spurs(g, 150)
  len <- sort(as.numeric(sf::st_length(p)))
  expect_equal(len, c(200, 1000))
  # nothing shorter than prune_m: unchanged, joined between junctions
  expect_equal(sum(as.numeric(sf::st_length(prune_spurs(g, 10)))), 1520)
})

test_that('roads: strips over lines of mask_categories, pruning and one skeleton per strip', {
  skip_if_not_installed('centerline')
  dir <- withr::local_tempdir()
  tmpl <- terra::rast(terra::ext(0, 3000, 0, 3000), resolution = 30, crs = 'EPSG:3005')
  terra::values(tmpl) <- 1
  tf <- file.path(dir, 'template.tif')
  terra::writeRaster(tmpl, tf)
  ln <- function(m) sf::st_linestring(m)
  rect <- function(x0, y0, x1, y1) {
    sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
  }
  # a trail (lfother) along the strip at x = 500; a strip at x = 2000, built 1990 in the
  # south and 2005 in the north, with a block sticking out to the east
  lines <- write_features(
    list(ln(rbind(c(100, 100), c(200, 100))), ln(rbind(c(500, 200), c(500, 1800)))),
    data.frame(
      category = c('road', 'lfother'),
      subtype = NA_character_,
      year = NA_integer_,
      file = 'bc.gdb'
    ),
    file.path(dir, 'lines.gpkg')
  )
  strips <- write_features(
    list(
      rect(450, 200, 550, 1800),
      rect(1950, 200, 2050, 1000),
      rect(1950, 1000, 2050, 1800),
      rect(2050, 1400, 2110, 1490)
    ),
    data.frame(
      category = 'road',
      subtype = NA_character_,
      year = c(2000L, 1990L, 2005L, 2005L),
      file = 'chip.gpkg'
    ),
    file.path(dir, 'strips.gpkg')
  )
  rb <- list(category = 'road', piece_m = 50, match_m = 100, min_strip_cells = 10)
  only <- function(rb, name) {
    x <- sf::st_read(
      build_roads(lines, strips, tf, rb, file.path(dir, name)),
      layer = 'disturbance',
      quiet = TRUE
    )
    x[x$how == 'strip_only', ]
  }
  joined <- function(x) {
    sf::st_cast(sf::st_line_merge(sf::st_cast(sf::st_union(x), 'MULTILINESTRING')), 'LINESTRING')
  }
  xmid <- function(x) sf::st_coordinates(sf::st_centroid(sf::st_geometry(x)))[, 1]
  # default: the strip over the trail becomes road; the strip at x = 2000 is two skeletons
  a <- only(rb, 'a.gpkg')
  expect_true(any(abs(xmid(a) - 500) < 100))
  expect_setequal(a$year[xmid(a) > 1500], c(1990L, 2005L))
  # mask_categories: nothing over the trail
  rb$mask_categories <- list('road', 'lfother')
  b <- only(rb, 'b.gpkg')
  expect_false(any(abs(xmid(b) - 500) < 100))
  # pruning and one skeleton per strip: a single line, dated along it
  rb$prune_m <- 150
  rb$dissolve_years <- TRUE
  ## keep = 1 thins from the polygon corners only: on a long straight strip the
  ## skeleton breaks up; adding points along the edges keeps it whole
  rb$keep <- 3
  d <- only(rb, 'd.gpkg')
  expect_length(joined(d), 1L)
  ymid <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(d)))[, 2]
  expect_true(all(d$year[ymid < 850] == 1990))
  expect_true(all(d$year[ymid > 1150] == 2005))
  expect_gt(sum(as.numeric(sf::st_length(d))), 1300)
  # min_line_m: the strip is shorter than 2 km, so nothing is added
  rb$min_line_m <- 2000
  expect_equal(nrow(only(rb, "e.gpkg")), 0L)
})

test_that('roads: connected lines shorter than min_line_m are dropped', {
  ln <- function(...) sf::st_linestring(rbind(...))
  g <- sf::st_sfc(
    # a 200 m line with a 150 m branch: 350 m connected
    ln(c(0, 0), c(200, 0)),
    ln(c(100, 0), c(100, 150)),
    # a 250 m line on its own
    ln(c(0, 500), c(250, 500)),
    crs = 3005
  )
  k <- drop_short_lines(g, 300)
  expect_length(k, 2L)
  expect_equal(sum(as.numeric(sf::st_length(k))), 350)
  expect_length(drop_short_lines(g[0], 300), 0L)
})
