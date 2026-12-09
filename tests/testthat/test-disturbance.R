# Human disturbance layers and the distance margin, with small made-up features

# Fine grid 8 x 8 cells of 30 m (240 m square); coarse template 120 m (factor 4);
# the template with a 60 m margin is 12 x 12 cells
d_grid <- function(dir) {
  fine <- terra::rast(
    xmin = 0,
    xmax = 240,
    ymin = 0,
    ymax = 240,
    res = 30,
    crs = 'EPSG:3154',
    vals = 1
  )
  f <- file.path(dir, 'fine.tif')
  terra::writeRaster(fine, f)
  tf <- make_templates(
    NULL,
    list(source = list(path = f), base_res = 30, factors = list(4)),
    'EPSG:3154',
    list(),
    file.path(dir, 'templates')
  )
  list(
    templates = tf,
    margin = make_margin_template(tf[1], 60, file.path(dir, 'templates', 'margin.tif'))
  )
}

# Made-up features: a road across the top row of the template (2015, and again
# as a duplicate in 2018), a road in the margin with no year, a trail, and harvest
d_source <- function(dir) {
  x <- sf::st_sf(
    Type = c('Highway', 'Highway', 'Highway', 'Trail', 'Harvest'),
    yr = c('2015-06-01', '2018', NA, '2001', '2010'),
    geometry = sf::st_sfc(
      sf::st_linestring(rbind(c(5, 225), c(235, 225))),
      sf::st_linestring(rbind(c(5, 225), c(235, 225))),
      sf::st_linestring(rbind(c(-45, 5), c(-45, 295))),
      sf::st_linestring(rbind(c(5, 105), c(235, 105))),
      sf::st_linestring(rbind(c(5, 45), c(235, 45))),
      crs = 'EPSG:3154'
    )
  )
  f <- file.path(dir, 'lines.gpkg')
  sf::st_write(x, f, quiet = TRUE)
  f
}
d_src <- list(
  url = 'made-up',
  files = list(list(
    file = 'lines.gpkg',
    year = list('yr'),
    rules = list(
      list(where = list(Type = 'Highway'), category = 'paved'),
      list(where = list(Type = 'Harvest'), category = 'drop'),
      list(category = 'lfother')
    )
  ))
)

test_that('make_margin_template extends the template by whole cells', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  m <- terra::rast(g$margin)
  expect_equal(unname(as.vector(terra::ext(m))), c(-60, 300, -60, 300))
  expect_equal(terra::res(m), c(30, 30))
  expect_true(all(terra::values(m) == 1))
  expect_equal(
    unname(as.vector(terra::ext(terra::rast(make_margin_template(
      g$templates[1],
      0,
      file.path(dir, 'm0.tif')
    ))))),
    c(0, 240, 0, 240)
  )
})

test_that('feature_year takes the first field with a year', {
  d <- data.table(
    a = c('1993-03-01', NA, 'unknown', NA),
    b = c(2001, 2005, 20070207, NA),
    c = as.POSIXct(c(NA, NA, NA, '2019-02-14 19:00:00'), tz = 'UTC')
  )
  expect_equal(feature_year(d, c('a', 'b', 'c')), c(1993L, 2005L, 2007L, 2019L))
  expect_equal(feature_year(d, character()), rep(NA_integer_, 4))
  expect_error(feature_year(d, 'nope', 'f.gpkg'), 'no year field "nope"')
})

test_that('disturbance_category uses the first matching rule', {
  d <- data.table(Industry = c('Transportation', 'Forestry', 'Urban/Rural', 'Mining'))
  fs <- list(
    file = 'roads',
    rules = list(
      list(where = list(Industry = list('Transportation', 'Urban/Rural')), category = 'paved'),
      list(where = list(Industry = 'Mining'), category = 'drop'),
      list(category = 'unpaved')
    )
  )
  expect_equal(as.vector(disturbance_category(d, fs)), c('paved', 'unpaved', 'paved', 'drop'))
  expect_equal(as.vector(disturbance_category(d, list(category = 'lfother'))), rep('lfother', 4))
  fs$rules[[3]] <- NULL
  expect_warning(out <- disturbance_category(d, fs), '1 features match no rule')
  expect_true(is.na(out[2]))
})

test_that('add_lookup adds columns from a table and warns about missing types', {
  dir <- withr::local_tempdir()
  f <- file.path(dir, 'reclass.csv')
  fwrite(
    data.table(
      TYPE_INDUS = c('Transportation', 'Mining '),
      TYPE_DISTU = c('Highway', 'Trail'),
      LF_Type = c('Highway', 'Other LF')
    ),
    f
  )
  d <- data.table(
    INDUSTRY = c('Transportation', 'Mining', 'Mining'),
    DISTURB = c('Highway', 'Trail', 'Trench')
  )
  lookup <- list(
    table = 'yt',
    by = list(INDUSTRY = 'TYPE_INDUS', DISTURB = 'TYPE_DISTU'),
    add = 'LF_Type'
  )
  expect_warning(out <- add_lookup(d, lookup, list(yt = f), 'lines.shp'), 'Mining / Trench \\(1\\)')
  expect_equal(out$LF_Type, c('Highway', 'Other LF', NA))
  expect_equal(out$DISTURB, d$DISTURB) # rows stay in order
  fwrite(
    data.table(
      TYPE_INDUS = c('Mining', 'Mining'),
      TYPE_DISTU = c('Trail', 'Trail'),
      LF_Type = c('Other LF', 'Unpaved Road')
    ),
    f
  )
  expect_error(add_lookup(d, lookup, list(yt = f), 'lines.shp'), 'more than one row')
})

test_that('disturbance features are sorted, dated and put on the grid with the margin', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  files <- d_source(dir)
  feats <- prep_disturbance_features(
    files,
    d_src,
    list(),
    g$margin,
    'EPSG:3154',
    file.path(dir, 'out', 'features.gpkg')
  )
  x <- sf::st_read(feats, layer = "disturbance", quiet = TRUE)
  expect_equal(sort(x$category), c('lfother', 'paved', 'paved', 'paved')) # harvest dropped
  expect_equal(sort(x$year, na.last = TRUE), c(2001L, 2015L, 2018L, NA))

  h <- disturbance_cells(feats, 'paved', g$margin)
  # top-row road: 8 cells from 2015 (the 2018 copy does not replace it);
  # margin road (y 5 to 295): 10 cells, no year (0 = every year)
  expect_equal(nrow(h), 18)
  expect_equal(sum(h$year == 2015), 8)
  expect_equal(sum(h$year == 0), 10)
  expect_equal(nrow(disturbance_cells(feats, 'quartz', g$margin)), 0)
  expect_equal(disturbance_years(h, 2012, 2024), c(2012L, 2015L))
})

test_that('the summary counts the features of each type in each category, dropped ones too', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  src_files <- d_source(dir)
  feats <- prep_disturbance_features(
    src_files,
    d_src,
    list(),
    g$margin,
    'EPSG:3154',
    file.path(dir, 'out', 'features_made.gpkg')
  )
  s <- summarize_disturbance(feats)
  expect_equal(unique(s$source), 'made')
  expect_equal(s$category, c('drop', 'lfother', 'paved'))
  expect_equal(s$type, c('Type=Harvest', 'Type=Trail', 'Type=Highway'))
  paved <- s[category == 'paved']
  expect_equal(paved$features, 3L)
  expect_equal(paved$length_km, 0.75) # 230 + 230 + 290 m
  expect_true(is.na(paved$area_km2))
  expect_equal(paved$no_year, 1L)
  expect_equal(c(paved$first_year, paved$last_year), c(2015L, 2018L))

  # a file with one category for all its features has no type
  one <- list(url = 'made-up', files = list(list(file = 'lines.gpkg', category = 'lfother')))
  s1 <- summarize_disturbance(prep_disturbance_features(
    src_files,
    one,
    list(),
    g$margin,
    'EPSG:3154',
    file.path(dir, 'out', 'features_one.gpkg')
  ))
  expect_equal(nrow(s1), 1)
  expect_true(is.na(s1$type))
  expect_equal(s1$features, 5L)
})

test_that('disturbance layers count every feature up to the year, and distances use the margin', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  feats <- prep_disturbance_features(
    d_source(dir),
    d_src,
    list(),
    g$margin,
    'EPSG:3154',
    file.path(dir, 'out', 'features.gpkg')
  )
  h <- disturbance_cells(feats, 'paved', g$margin)
  out <- file.path(dir, 'layers')
  pa <- build_disturbance_layers(
    h,
    'pa',
    120,
    c(2012, 2016),
    g$templates,
    out,
    'disturb_paved',
    g$margin
  )
  expect_equal(basename(pa), c('disturb_paved_pa_120m_2012.tif', 'disturb_paved_pa_120m_2016.tif'))
  expect_equal(as.vector(terra::values(terra::rast(pa[1]))), c(0, 0, 0, 0)) # margin road is outside
  expect_equal(as.vector(terra::values(terra::rast(pa[2]))), c(1, 1, 0, 0))
  dens <- build_disturbance_layers(
    h,
    'dens',
    120,
    2016,
    g$templates,
    out,
    'disturb_paved',
    g$margin
  )
  expect_equal(as.vector(terra::values(terra::rast(dens))), c(0.25, 0.25, 0, 0))
  # in 2012 only the margin road (cell centres at x = -45) counts: fine cells in
  # columns 0-3 are 60-150 m from it (mean 105), columns 4-7 180-270 m (mean 225)
  dist <- build_disturbance_layers(
    h,
    'dist',
    120,
    2012,
    g$templates,
    out,
    'disturb_paved',
    g$margin
  )
  expect_equal(as.vector(terra::values(terra::rast(dist))), c(105, 225, 105, 225), tolerance = 1e-4)
})

test_that('harvest cells numbered on the margin grid give the same layers', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  # fine cell 1 (row 0, col 0) is margin cell 2 * 12 + 2 + 1 = 27; margin cell 1 is outside
  plain <- build_harvest_layers(
    data.table(cell = 1, year = 2015L),
    'pa',
    120,
    2015,
    2,
    g$templates,
    file.path(dir, 'a')
  )
  marg <- build_harvest_layers(
    data.table(cell = c(27, 1), year = 2015L),
    'pa',
    120,
    2015,
    2,
    g$templates,
    file.path(dir, 'b'),
    margin = g$margin
  )
  expect_equal(
    as.vector(terra::values(terra::rast(marg))),
    as.vector(terra::values(terra::rast(plain)))
  )
})

test_that('pick_layer_files can fill years from the latest earlier layer', {
  files <- file.path('out', sprintf('disturb_paved_pa_240m_%d.tif', c(2012, 2016)))
  expect_equal(
    pick_layer_files(files, 'disturb_paved_pa', 240, 2012, 2017, fill = TRUE),
    files[c(1, 1, 1, 1, 2, 2)]
  )
  expect_error(
    pick_layer_files(files, 'disturb_paved_pa', 240, 2010, 2012, fill = TRUE),
    '2010, 2011'
  )
})

test_that('check_config catches disturbance classes no rule gives', {
  cfg <- test_config()
  cfg$layers[name == 'dist_paved_240', class := 'pavement']
  expect_error(check_config(cfg), 'class not given to any feature.*dist_paved_240')
})


test_that('rules can match patterns and give unpaved roads a type', {
  d <- data.table(
    Surface = c(
      'Paved 2 Lane',
      'Paved 2  Lane',
      'Loose 1 Lane',
      'Winter Ice Road',
      'Rough 2 Lane',
      'Ferry'
    ),
    Use = c('Public', 'Public', 'Forestry', 'Oil', 'Public', 'Public')
  )
  fs <- list(
    file = 'roads.gpkg',
    rules = list(
      list(match = list(Surface = '^Ferry'), category = 'drop'),
      list(match = list(Surface = '^Paved'), category = 'paved'),
      list(match = list(Surface = '^Winter'), category = 'unpaved', subtype = 'winter'),
      list(where = list(Use = c('Forestry', 'Oil')), category = 'unpaved', subtype = 'resource'),
      list(category = 'unpaved', subtype = 'all-season')
    )
  )
  cat <- disturbance_category(d, fs)
  expect_equal(as.vector(cat), c('paved', 'paved', 'unpaved', 'unpaved', 'unpaved', 'drop'))
  expect_equal(
    disturbance_subtype(d, fs, attr(cat, 'rule')),
    c(NA, NA, 'resource', 'winter', 'all-season', NA)
  )
  # a whole file, or a field
  expect_equal(
    disturbance_subtype(
      d,
      list(file = 'x', category = 'unpaved', subtype = 'resource'),
      rep(NA_integer_, 6)
    ),
    rep('resource', 6)
  )
  expect_equal(
    disturbance_subtype(
      d,
      list(file = 'x', category = 'unpaved', subtype_field = 'Use'),
      rep(NA_integer_, 6)
    ),
    d$Use
  )
})

test_that('kept columns and the combined lines and polygons files', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  src_files <- d_source(dir)
  ka <- d_src
  ka$files[[1]]$keep <- list('Type')
  a <- prep_disturbance_features(
    src_files,
    ka,
    list(),
    g$margin,
    'EPSG:3154',
    file.path(dir, 'out', 'features_a.gpkg')
  )
  expect_true('Type' %in% names(sf::st_read(a, layer = 'disturbance', quiet = TRUE)))
  p <- sf::st_sf(
    id = 1,
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(10, 10), c(50, 10), c(50, 50), c(10, 10)))),
      crs = 'EPSG:3154'
    )
  )
  pf <- file.path(dir, 'polys.gpkg')
  sf::st_write(p, pf, quiet = TRUE)
  b <- prep_disturbance_features(
    pf,
    list(url = 'x', files = list(list(file = 'polys.gpkg', category = 'otherpoly'))),
    list(),
    g$margin,
    'EPSG:3154',
    file.path(dir, 'out', 'features_b.gpkg')
  )
  f <- combine_disturbance_features(
    c(a = a, b = b),
    list(
      regions = list(a = 'YT', b = 'BC'),
      files = list(lines = 'lines.gpkg', areal = 'areal.gpkg')
    ),
    file.path(dir, 'combined')
  )
  l <- sf::st_read(f[1], quiet = TRUE)
  r <- sf::st_read(f[2], quiet = TRUE)
  expect_equal(nrow(l), 4)
  expect_equal(nrow(r), 1)
  expect_equal(unique(l$region), 'YT')
  expect_equal(r$region, 'BC')
  expect_true(is.na(r$Type))
  expect_equal(names(l)[1:6], c('region', 'source', 'file', 'category', 'subtype', 'year'))
  # sources with different kept columns stack fine for the cells
  expect_equal(nrow(disturbance_cells(c(a, b), 'paved', g$margin)), 18)
})

test_that('a file can name its layer, keep only some features and move some', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  f <- file.path(dir, 'snapshots.gpkg')
  line <- function(y) sf::st_linestring(rbind(c(5, y), c(235, y)))
  sf::st_write(
    sf::st_sf(Type = 'Highway', Zone = 'A', geometry = sf::st_sfc(line(225), crs = 'EPSG:3154')),
    f,
    layer = 'y2010',
    quiet = TRUE
  )
  sf::st_write(
    sf::st_sf(
      Type = 'Trail',
      Zone = c('A', NA, 'B'),
      geometry = sf::st_sfc(line(105), line(45), line(165), crs = 'EPSG:3154')
    ),
    f,
    layer = 'y2020',
    append = TRUE,
    quiet = TRUE
  )
  fs <- list(file = 'snapshots.gpkg', category = 'lfother')
  read <- function(fs, out) {
    feats <- prep_disturbance_features(
      f,
      list(url = 'made-up', files = list(fs)),
      list(),
      g$margin,
      'EPSG:3154',
      file.path(dir, 'out', out)
    )
    sf::st_read(feats, layer = 'disturbance', quiet = TRUE)
  }
  ys <- function(x) sort(sf::st_coordinates(x)[, 'Y'])

  # without layer, the first; with it, the one named
  expect_equal(nrow(read(fs, 'first.gpkg')), 1)
  fs$layer <- 'y2020'
  expect_equal(nrow(read(fs, 'named.gpkg')), 3)
  expect_error(read(modifyList(fs, list(layer = 'y2030')), 'none.gpkg'), 'no layer "y2030"')

  # filter: zone A or no zone ('' = missing); the summary counts only those
  fs$filter <- list(where = list(Zone = list('', 'A')))
  x <- read(fs, 'filtered.gpkg')
  expect_equal(ys(x), c(45, 45, 105, 105))
  expect_equal(summarize_disturbance(file.path(dir, 'out', 'filtered.gpkg'))$features, 2L)

  # shift: zone A moved up 30 m, the other left in place
  fs$shift <- list(dx = 0, dy = 30, where = list(Zone = 'A'))
  expect_equal(ys(read(fs, 'shifted.gpkg')), c(45, 45, 135, 135))
  fs$shift <- list(dx = '0', dy = 30, where = list(Zone = 'A'))
  expect_error(read(fs, 'bad.gpkg'), 'shift needs numbers dx and dy')
  fs$shift <- list(dx = 0, dy = 30, where = list(Herd = 'A'))
  expect_error(read(fs, 'nofield.gpkg'), 'no field "Herd" for shift')
})

test_that('a source can be a folder on this computer', {
  dir <- withr::local_tempdir()
  src <- file.path(dir, 'data', 'cws')
  dir.create(src, recursive = TRUE)
  writeLines('x', file.path(src, 'roads.shp'))
  writeLines('x', file.path(src, 'roads.dbf'))
  dir.create(file.path(src, 'snapshots.gdb'))
  expect_equal(
    local_disturbance(
      'cws',
      c('roads.shp', 'snapshots.gdb'),
      list(data_in = file.path(dir, 'data'))
    ),
    file.path(src, c('roads.shp', 'snapshots.gdb', 'roads.dbf'))
  )
  expect_error(local_disturbance(src, 'polys.gpkg', list()), 'Not in .*: polys.gpkg')
  expect_error(local_disturbance('nowhere', 'a.gpkg', list()), 'folder not found: nowhere')

  # the source's first target reads the folder instead of downloading
  built <- data.table(build = 'disturb_dens', class = 'road', resolution = 90L)
  dcfg <- list(sources = list(cws = list(path = 'cws', files = list(list(file = 'roads.shp')))))
  tl <- targets_disturbance(built, dcfg)
  first <- tl[[1]]
  expect_equal(first$settings$name, 'disturb_download_cws')
  expect_match(deparse(first$command$expr[[1]]), 'local_disturbance')
})

test_that('a file can be clipped to inside or outside an area', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  crs <- 'EPSG:3154'
  ## the area: the left half of the grid
  area <- file.path(dir, 'area.gpkg')
  sf::st_write(
    sf::st_sf(
      name = 'left',
      geometry = sf::st_sfc(
        sf::st_polygon(list(rbind(c(0, 0), c(120, 0), c(120, 240), c(0, 240), c(0, 0)))),
        crs = crs
      )
    ),
    area,
    quiet = TRUE
  )
  ## lines: one crossing the edge, one wholly inside, one wholly outside, one ending on the edge
  f <- file.path(dir, 'roads.gpkg')
  ln <- function(x0, x1, y) sf::st_linestring(rbind(c(x0, y), c(x1, y)))
  sf::st_write(
    sf::st_sf(
      id = c('cross', 'in', 'out', 'touch'),
      geometry = sf::st_sfc(
        ln(5, 235, 105),
        ln(5, 100, 45),
        ln(150, 235, 165),
        ln(120, 235, 225),
        crs = crs
      )
    ),
    f,
    quiet = TRUE
  )
  read <- function(keep, out) {
    fs <- list(
      file = 'roads.gpkg',
      category = 'road',
      keep = 'id',
      clip = list(area = 'left', keep = keep)
    )
    feats <- prep_disturbance_features(
      f,
      list(url = 'made-up', files = list(fs)),
      list(),
      g$margin,
      crs,
      file.path(dir, 'out', out),
      areas = list(left = area)
    )
    x <- sf::st_read(feats, layer = 'disturbance', quiet = TRUE)
    stats::setNames(as.numeric(sf::st_length(x)), x$id)[order(x$id)]
  }
  ## inside: the crossing line cut at x = 120, the touching one left out (a point, not a line)
  expect_equal(read('inside', 'in.gpkg'), c(cross = 115, `in` = 95))
  expect_equal(read('outside', 'out.gpkg'), c(cross = 115, out = 85, touch = 115))
  expect_error(read('beside', 'bad.gpkg'), 'clip keep must be inside or outside')
  fs <- list(file = 'roads.gpkg', category = 'road', clip = list(area = 'right'))
  expect_error(
    prep_disturbance_features(
      f,
      list(url = 'made-up', files = list(fs)),
      list(),
      g$margin,
      crs,
      file.path(dir, 'out', 'none.gpkg'),
      areas = list(left = area)
    ),
    'no area "right"'
  )

  ## targets: one per area; only sources that clip are given areas
  built <- data.table(build = 'disturb_dens', class = 'road', resolution = 90L)
  dcfg <- list(
    areas = list(left = list(path = 'bounds', file = 'area.gpkg')),
    sources = list(
      a = list(url = 'made-up', files = list(list(file = 'a.gpkg', clip = list(area = 'left')))),
      b = list(url = 'made-up', files = list(list(file = 'b.gpkg')))
    )
  )
  tl <- targets_disturbance(built, dcfg)
  nms <- purrr::map_chr(tl, function(t) t$settings$name)
  expect_match(
    deparse(tl[[which(nms == 'disturb_area_left')]]$command$expr[[1]]),
    'local_disturbance'
  )
  cmd_a <- tl[[which(nms == 'disturb_features_a')]]$command$expr[[1]]
  cmd_b <- tl[[which(nms == 'disturb_features_b')]]$command$expr[[1]]
  expect_identical(cmd_a$areas, quote(list(left = disturb_area_left)))
  expect_null(cmd_b$areas)
})

test_that('yearly snapshots are read once each, every feature from its first snapshot', {
  dir <- withr::local_tempdir()
  g <- d_grid(dir)
  line <- function(y) sf::st_linestring(rbind(c(5, y), c(235, y)))
  snap <- function(yrs, ys) {
    sf::st_sf(
      Type = 'road',
      Zone = 'A',
      YEAR = yrs,
      geometry = sf::st_sfc(purrr::map(ys, line), crs = 'EPSG:3154')
    )
  }
  # cumulative snapshots: the 1990 road is hidden by later disturbance in 2003
  snaps <- list(
    s2001 = snap(c(1990L, 2001L), c(225, 195)),
    s2002 = snap(c(1990L, 2001L, 2002L), c(225, 195, 165)),
    s2003 = snap(c(2001L, 2002L), c(195, 165))
  )
  f <- file.path(dir, 'cumulative.gpkg')
  for (nm in names(snaps)) {
    sf::st_write(snaps[[nm]], f, layer = nm, append = nm != 's2001', quiet = TRUE)
  }
  for (y in 2001:2003) {
    sf::st_write(snaps[[paste0('s', y)]], file.path(dir, sprintf('snap_%d.gpkg', y)), quiet = TRUE)
  }
  # read each entry on its own, then sort them, as the targets do
  run <- function(src, files, out) {
    src <- expand_yearly_files(list(sources = list(s = src)))$sources$s
    labs <- disturbance_file_labels(src$files)
    reads <- purrr::map2_chr(src$files, labs, function(fs, lab) {
      read_disturbance_file(
        pick_disturbance_file(files, fs$file),
        fs,
        g$margin,
        file.path(dir, 'read', out, paste0(lab, '.gpkg'))
      )
    })
    feats <- sort_disturbance_features(
      reads,
      src,
      list(),
      'EPSG:3154',
      file.path(dir, 'out', paste0(out, '.gpkg'))
    )
    list(
      x = sf::st_read(feats, layer = 'disturbance', quiet = TRUE),
      labs = labs,
      reads = reads,
      feats = feats
    )
  }
  yearly <- list(from = 2001, to = 2003, field = 'YEAR')

  # one file, a layer per year
  src <- list(
    url = 'made-up',
    files = list(list(
      file = 'cumulative.gpkg',
      layer = 's{year}',
      year = 'YEAR',
      category = 'road',
      yearly = yearly
    ))
  )
  ex <- expand_yearly_files(list(sources = list(s = src)))$sources$s$files
  expect_length(ex, 3)
  expect_equal(purrr::map_chr(ex, 'layer'), c('s2001', 's2002', 's2003'))
  expect_equal(
    purrr::map_chr(ex, 'sql_where'),
    c('"YEAR" <= 2001', '"YEAR" = 2002', '"YEAR" = 2003')
  )
  expect_equal(disturbance_file_labels(ex), paste0('cumulative_', 2001:2003))
  r <- run(src, f, 'one')
  expect_equal(sort(r$x$year), c(1990L, 2001L, 2002L))
  expect_equal(unique(r$x$file), 'cumulative.gpkg')
  expect_equal(summarize_disturbance(r$feats)$features, 3L)

  # a file per year; a shift (applied when sorting) moves them all
  src$files[[1]]$file <- 'snap_{year}.gpkg'
  src$files[[1]]$layer <- NULL
  src$files[[1]]$shift <- list(dx = 0, dy = -30, where = list(Zone = 'A'))
  r <- run(src, file.path(dir, sprintf('snap_%d.gpkg', 2001:2003)), 'per_year')
  expect_equal(r$labs, paste0('snap_', 2001:2003))
  expect_equal(sort(r$x$year), c(1990L, 2001L, 2002L))
  expect_equal(unique(r$x$file), 'snap_{year}.gpkg')
  expect_equal(sort(unique(sf::st_coordinates(r$x)[, 'Y'])), c(135, 165, 195))
  # a year with nothing of its own still reads (an empty layer)
  expect_equal(nrow(sf::st_read(r$reads[3], layer = 'features', quiet = TRUE)), 0)

  # an existing sql_where is kept
  src$files[[1]]$sql_where <- '"Type" = \'road\''
  ex <- expand_yearly_files(list(sources = list(s = src)))$sources$s$files
  expect_equal(ex[[2]]$sql_where, '("Type" = \'road\') AND "YEAR" = 2002')

  # organize_polygons: same features, the setting restored afterwards
  src$files[[1]]$sql_where <- NULL
  src$files[[1]]$organize_polygons <- 'skip'
  before <- Sys.getenv('OGR_ORGANIZE_POLYGONS', unset = NA)
  r <- run(src, file.path(dir, sprintf('snap_%d.gpkg', 2001:2003)), 'skip')
  expect_equal(sort(r$x$year), c(1990L, 2001L, 2002L))
  expect_identical(Sys.getenv('OGR_ORGANIZE_POLYGONS', unset = NA), before)
  src$files[[1]]$organize_polygons <- 'fast'
  expect_error(
    run(src, file.path(dir, sprintf('snap_%d.gpkg', 2001:2003)), 'bad'),
    'organize_polygons must be'
  )

  # settings checked
  bad <- function(...) {
    s <- src
    s$files[[1]]$yearly <- modifyList(yearly, list(...))
    expand_yearly_files(list(sources = list(s = s)))
  }
  expect_error(bad(to = 1999), 'yearly needs years from and to')
  expect_error(bad(field = NULL), 'yearly needs the field')
  src$files[[1]]$file <- 'snap.gpkg'
  expect_error(expand_yearly_files(list(sources = list(s = src))), 'needs \\{year\\}')
  expect_error(pick_disturbance_file(f, 'other.gpkg'), 'other.gpkg was not downloaded')
})

test_that('a source read file by file: a target per file, and rules do not re-read', {
  built <- data.table(build = 'disturb_dens', class = 'road', resolution = 90L)
  src <- list(
    path = 'chip',
    subfolder = 'Deliver',
    files = list(list(
      file = 'snap_{year}.gpkg',
      year = 'YEAR',
      organize_polygons = 'skip',
      rules = list(list(where = list(Type = 'road'), category = 'road')),
      yearly = list(from = 2001, to = 2003, field = 'YEAR')
    ))
  )
  tl <- function(src) {
    dcfg <- expand_yearly_files(list(sources = list(chip = src)))
    unlist(targets_disturbance(built, dcfg), recursive = TRUE)
  }
  t1 <- tl(src)
  nms <- purrr::map_chr(t1, function(x) x$settings$name)
  expect_true(all(
    c(
      'disturb_download_chip',
      paste0('disturb_file_chip_snap_', 2001:2003),
      paste0('disturb_read_chip_snap_', 2001:2003),
      'disturb_features_chip'
    ) %in%
      nms
  ))
  cmd <- function(t, nm) {
    deparse(t[[match(nm, purrr::map_chr(t, function(x) x$settings$name))]]$command$expr)
  }
  # files wanted are in the subfolder
  expect_match(paste(cmd(t1, 'disturb_download_chip'), collapse = ''), 'Deliver/snap_2001.gpkg')
  expect_match(paste(cmd(t1, 'disturb_features_chip'), collapse = ''), 'sort_disturbance_features')

  # a changed rule changes only the sorting step; another year adds steps, the others stay
  src2 <- src
  src2$files[[1]]$rules[[1]]$category <- 'paved'
  src2$files[[1]]$yearly$to <- 2004
  t2 <- tl(src2)
  for (y in 2001:2003) {
    for (k in c('disturb_file_chip_snap_', 'disturb_read_chip_snap_')) {
      expect_identical(cmd(t1, paste0(k, y)), cmd(t2, paste0(k, y)))
    }
  }
  expect_false(identical(cmd(t1, 'disturb_features_chip'), cmd(t2, 'disturb_features_chip')))
  expect_true('disturb_read_chip_snap_2004' %in% purrr::map_chr(t2, function(x) x$settings$name))

  # a source without yearly files, and not asked to, is read as before
  src3 <- list(path = 'chip', files = list(list(file = 'roads.shp', category = 'road')))
  t3 <- tl(src3)
  expect_match(paste(cmd(t3, 'disturb_features_chip'), collapse = ''), 'prep_disturbance_features')
  src3$read_each_file <- TRUE
  expect_true('disturb_read_chip_roads' %in% purrr::map_chr(tl(src3), function(x) x$settings$name))
})
