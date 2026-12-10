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
