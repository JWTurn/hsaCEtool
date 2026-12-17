# Tree species layers from VRI releases, with small made-up grids, polygons and events

# Templates: 8 x 2 cells of 30 m, 4 x 1 of 60 m, and the 30 m grid with a one-cell margin
species_templates <- function(dir) {
  one <- function(res, xmin, xmax, ymin, ymax, name) {
    r <- terra::rast(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      res = res,
      crs = 'EPSG:3154'
    )
    terra::values(r) <- 1L
    f <- file.path(dir, name)
    terra::writeRaster(r, f, datatype = 'INT1U')
    f
  }
  list(
    templates = c(
      one(30, 0, 240, 0, 60, 'template_30m.tif'),
      one(60, 0, 240, 0, 60, 'template_60m.tif')
    ),
    margin = one(30, -30, 270, -30, 90, 'template_margin.tif')
  )
}

# Cell number in the margin grid (10 x 4) of a 30 m cell (row, col from 0)
margin_cell <- function(row, col) (row + 1L) * 10L + (col + 1L) + 1L

# One release: ID raster on the margin grid (column k of the template holds polygon
# `ids[k]`, 0 = none) and its polygon table
species_release <- function(dir, label, ids, tab, margin) {
  r <- terra::rast(margin)
  v <- matrix(0L, 4, 10)
  v[2:3, 2:9] <- rep(ids, each = 2)
  terra::values(r) <- as.vector(t(v))
  f <- file.path(dir, sprintf('vri_%d_id.tif', label))
  terra::writeRaster(r, f, datatype = 'INT4S', NAflag = 0, overwrite = TRUE)
  p <- file.path(dir, sprintf('vri_%d_polygons.parquet', label))
  nanoparquet::write_parquet(tab, p)
  c(f, p)
}

# Polygon table: subalpine fir (BL) and hybrid spruce (SX) in every polygon
species_polys <- function(ids, bl, cc, ref, age, treed = TRUE, zone = 'ESSF', sub = 'wc') {
  data.frame(
    FEATURE_ID = ids,
    BCLCS_LEVEL_1 = 'V',
    BCLCS_LEVEL_2 = ifelse(treed, 'T', 'N'),
    CROWN_CLOSURE = cc,
    PROJ_AGE_1 = age,
    PROJECTED_DATE = as.Date('2025-01-01'),
    REFERENCE_YEAR = ref,
    BEC_ZONE_CODE = zone,
    BEC_SUBZONE = sub,
    SPECIES_CD_1 = 'BL',
    SPECIES_PCT_1 = bl,
    SPECIES_CD_2 = 'SX',
    SPECIES_PCT_2 = 100 - bl,
    SPECIES_CD_3 = NA_character_,
    SPECIES_PCT_3 = NA_real_,
    SPECIES_CD_4 = NA_character_,
    SPECIES_PCT_4 = NA_real_,
    SPECIES_CD_5 = NA_character_,
    SPECIES_PCT_5 = NA_real_,
    SPECIES_CD_6 = NA_character_,
    SPECIES_PCT_6 = NA_real_
  )
}

species_crosswalk_file <- function(dir) {
  f <- file.path(dir, 'crosswalk.csv')
  data.table::fwrite(
    data.table::data.table(
      source = c('SCANFI', rep('VRI', 6)),
      code = c('ABIE_LAS', 'BL', 'SX', 'SE', 'H', 'H', 'DR'),
      model_species = c('Abie_las', 'Abie_las', 'Pice_spp', 'Pice_spp', 'Tsug_het', 'Tsug_mer', ''),
      bec_zone = c('', '', '', '', 'ICH;CWH;ESSFwc', 'MH;ESSFvc', '')
    ),
    f
  )
  f
}

regrowth_test <- list(
  regen_cover_pct = 25,
  years_to_cover = list('25' = list(harvest = 20, fire = 25)),
  photo_age_margin = 5
)

# Two releases, as of 2015 and 2024. Columns of the template (both rows alike):
#  1 not disturbed           -> newest release (2024)
#  2 harvested 2020          -> 2015 release until 2020, then regenerating
#  3 harvested 2010          -> regenerating (0)
#  4 burned 2005, photographed 2019, stand from 1950 -> standing forest, 2024 release
#  5 non-treed polygon       -> 0
#  6 no VRI polygon          -> missing
#  7 harvested 2024 (= the 2024 release's as-of year) -> 2015 release; an "edge" cell
#  8 harvested 2000          -> regenerating until 2020, then the 2024 release
species_case <- function(dir) {
  tf <- species_templates(dir)
  ids_a <- c(1:5, 0L, 7:8)
  a <- species_release(
    dir,
    2016L,
    ids_a,
    species_polys(ids_a[ids_a > 0], 70, 40, 2010L, 109L, treed = ids_a[ids_a > 0] != 5),
    tf$margin
  )
  ids_b <- c(101:105, 0L, 107:108)
  ref_b <- c(1999L, 1999L, 1999L, 2019L, 1999L, 1999L, 1999L) # photos before the cuts
  b <- species_release(
    dir,
    2025L,
    ids_b,
    species_polys(ids_b[ids_b > 0], 60, 50, ref_b, 75L, treed = ids_b[ids_b > 0] != 105),
    tf$margin
  )
  ev <- data.table::data.table(
    col = c(1L, 2L, 3L, 6L, 7L),
    year = c(2020L, 2010L, 2005L, 2024L, 2000L)
  )
  ev <- ev[, .(cell = c(margin_cell(0L, col), margin_cell(1L, col)), year = rep(year, 2)), by = col]
  harvest <- ev[col != 3L, .(cell, year)]
  fire <- ev[col == 3L, .(cell, year)]
  list(
    tf = tf,
    grids = list(a, b),
    events = disturbance_events(harvest, fire),
    crosswalk = species_crosswalk_file(dir)
  )
}

test_that('species share and crown follow the release, regrowth and edge rules', {
  dir <- withr::local_tempdir()
  k <- species_case(dir)
  out <- file.path(dir, 'out')
  build <- function(year) {
    build_species_year(
      k$grids,
      c(2015L, 2024L),
      year,
      k$events,
      k$crosswalk,
      c('Pice_spp', 'Abie_las'),
      regrowth_test,
      c(30, 60),
      list('30' = 30),
      k$tf$templates,
      out,
      margin = k$tf$margin
    )
  }
  f18 <- build(2018L)
  expect_true(file.path(out, 'species_share_cell_Abie_las_30m_2018.tif') %in% f18)
  expect_true(file.path(out, 'species_crown_Pice_spp_30m_2018.tif') %in% f18)
  expect_false(file.path(out, 'species_share_Abie_las_60m_2018.tif') %in% f18) # no window at 60 m
  row1 <- function(f) {
    v <- terra::values(terra::rast(f))[1:8, 1]
    v[is.nan(v)] <- NA # missing float cells read back as NaN
    v
  }
  share <- row1(file.path(out, 'species_share_cell_Abie_las_30m_2018.tif'))
  expect_equal(share, c(0.6, 0.7, 0, 0.6, 0, NA, 0.7, 0), tolerance = 1e-6)
  crown <- row1(file.path(out, 'species_crown_cell_Abie_las_30m_2018.tif'))
  expect_equal(crown, c(0.3, 0.28, 0, 0.3, 0, NA, 0.28, 0), tolerance = 1e-6)
  spruce <- row1(file.path(out, 'species_share_cell_Pice_spp_30m_2018.tif'))
  expect_equal(spruce, c(0.4, 0.3, 0, 0.4, 0, NA, 0.3, 0), tolerance = 1e-6)
  # 60 m: means of the 30 m cells with a value
  c60 <- terra::values(terra::rast(file.path(out, 'species_share_cell_Abie_las_60m_2018.tif')))[, 1]
  expect_equal(c60, c(0.65, 0.3, 0, 0.35), tolerance = 1e-6)
  s <- data.table::fread(file.path(out, 'species_summary_2018.csv'))
  expect_equal(s$cells, 16)
  expect_equal(s$no_vri, 2)
  expect_equal(s$regen_harvest, 4)
  expect_equal(s$regen_fire, 0)
  expect_equal(s$standing_after_event, 2)
  expect_equal(s$release_asof_2015, 4)
  expect_equal(s$edge_cells, 2)
  expect_equal(s$edge_differ, 2)
  expect_equal(s$edge_mean_change, 0.1, tolerance = 1e-6)

  # 2021: column 2 harvested in 2020 is regenerating; column 8 (cut 2000) has regrown
  build(2021L)
  share <- row1(file.path(out, 'species_share_cell_Abie_las_30m_2021.tif'))
  expect_equal(share, c(0.6, 0, 0, 0.6, 0, NA, 0.7, 0.6), tolerance = 1e-6)
})

test_that('harvest classes: regenerating and regrown cutblocks, by the same rules', {
  dir <- withr::local_tempdir()
  k <- species_case(dir)
  out <- file.path(dir, 'out')
  build <- function(year, hc = c('regen', 'regrown')) {
    build_species_year(
      k$grids,
      c(2015L, 2024L),
      year,
      k$events,
      k$crosswalk,
      c('Pice_spp', 'Abie_las'),
      regrowth_test,
      c(30, 60),
      list('30' = 30),
      k$tf$templates,
      out,
      margin = k$tf$margin,
      harvest_classes = hc
    )
  }
  row1 <- function(f) terra::values(terra::rast(f))[1:8, 1]
  f18 <- build(2018L)
  expect_true(file.path(out, 'harvest_class_cell_regen_30m_2018.tif') %in% f18)
  expect_true(file.path(out, 'harvest_class_regrown_30m_2018.tif') %in% f18)
  # 2018: cut 2010 and 2000 regenerating; the fire, later cuts and no-VRI cells are not
  expect_equal(
    row1(file.path(out, 'harvest_class_cell_regen_30m_2018.tif')),
    c(0, 0, 1, 0, 0, 0, 0, 1)
  )
  expect_equal(row1(file.path(out, 'harvest_class_cell_regrown_30m_2018.tif')), rep(0, 8))
  # 2021: cut 2020 and 2010 regenerating; cut 2000 has regrown
  build(2021L)
  expect_equal(
    row1(file.path(out, 'harvest_class_cell_regen_30m_2021.tif')),
    c(0, 1, 1, 0, 0, 0, 0, 0)
  )
  expect_equal(
    row1(file.path(out, 'harvest_class_cell_regrown_30m_2021.tif')),
    c(0, 0, 0, 0, 0, 0, 0, 1)
  )
  # 60 m: share of all cells, VRI or not
  c60 <- terra::values(terra::rast(file.path(out, 'harvest_class_cell_regen_60m_2021.tif')))[, 1]
  expect_equal(c60, c(0.5, 0.5, 0, 0))
  expect_equal(data.table::fread(file.path(out, 'species_summary_2021.csv'))$regrown_harvest, 2)
  # species layers are the same with or without the classes
  sp <- terra::values(terra::rast(file.path(out, 'species_share_cell_Abie_las_30m_2021.tif')))
  build(2021L, character())
  expect_equal(
    terra::values(terra::rast(file.path(out, 'species_share_cell_Abie_las_30m_2021.tif'))),
    sp
  )
  expect_error(build(2021L, 'old'), 'must be among regen, regrown')
  # with no cut burned since, the last-event classes are the same
  build(2021L, c('regen_last', 'regrown_last'))
  expect_equal(
    row1(file.path(out, 'harvest_class_cell_regrown_last_30m_2021.tif')),
    c(0, 0, 0, 0, 0, 0, 0, 1)
  )
})

test_that('harvest classes: a cut burned since, and mean years since harvest', {
  dir <- withr::local_tempdir()
  k <- species_case(dir)
  out <- file.path(dir, 'out')
  # the cut of 2000 burns in 2019
  ev <- k$events
  fire <- rbind(
    ev[type == 'fire', .(cell, year)],
    ev[type == 'harvest' & year == 2000L, .(cell, year = 2019L)]
  )
  events <- disturbance_events(ev[type == 'harvest', .(cell, year)], fire)
  f <- build_species_year(
    k$grids,
    c(2015L, 2024L),
    2021L,
    events,
    k$crosswalk,
    c('Pice_spp', 'Abie_las'),
    regrowth_test,
    c(30, 60),
    list('30' = 30),
    k$tf$templates,
    out,
    margin = k$tf$margin,
    harvest_classes = c('regen', 'regrown', 'regrown_last'),
    harvest_ages = c('regen', 'regrown')
  )
  row1 <- function(f) {
    v <- terra::values(terra::rast(f))[1:8, 1]
    v[is.nan(v)] <- NA
    v
  }
  # by the last harvest it is still a regrown cut; by the last event it is not
  expect_equal(
    row1(file.path(out, 'harvest_class_cell_regrown_30m_2021.tif')),
    c(0, 0, 0, 0, 0, 0, 0, 1)
  )
  expect_equal(row1(file.path(out, 'harvest_class_cell_regrown_last_30m_2021.tif')), rep(0, 8))
  # years since harvest of the class's cells: cut 2020 and 2010 regenerating, 2000 regrown
  expect_equal(
    row1(file.path(out, 'harvest_class_age_cell_regen_30m_2021.tif')),
    c(NA, 1, 11, NA, NA, NA, NA, NA)
  )
  expect_equal(
    row1(file.path(out, 'harvest_class_age_cell_regrown_30m_2021.tif')),
    c(NA, NA, NA, NA, NA, NA, NA, 21)
  )
  # 60 m: the mean over the class's cells only
  a60 <- terra::values(terra::rast(file.path(out, 'harvest_class_age_cell_regen_60m_2021.tif')))[,
    1
  ]
  a60[is.nan(a60)] <- NA
  expect_equal(a60, c(1, 11, NA, NA))
  # window: a mean of the ages nearby, missing where the window has no such cut
  w <- row1(file.path(out, 'harvest_class_age_regen_30m_2021.tif'))
  expect_true(w[2] > 1 && w[2] < 11)
  expect_true(is.na(w[6]))
  expect_true(file.path(out, 'harvest_class_age_regrown_30m_2021.tif') %in% f)
  expect_false(file.path(out, 'harvest_class_age_regen_last_30m_2021.tif') %in% f)
  s <- data.table::fread(file.path(out, 'species_summary_2021.csv'))
  expect_equal(s$regrown_harvest_any, 2)
  expect_equal(s$regrown_harvest, 0)
})

test_that('stand values: standing treed share and broadleaf share of regrown cuts', {
  dir <- withr::local_tempdir()
  k <- species_case(dir)
  out <- file.path(dir, 'out')
  # the regrown cut (column 8, cut 2000) is 60% subalpine fir and 40% red alder in 2024
  tab <- nanoparquet::read_parquet(k$grids[[2]][2])
  tab$SPECIES_CD_2[tab$FEATURE_ID == 108] <- 'DR'
  nanoparquet::write_parquet(tab, k$grids[[2]][2])
  typed <- file.path(dir, 'crosswalk_typed.csv')
  xw <- data.table::fread(k$crosswalk)
  xw[, type := c('Conifer', 'Conifer', 'Conifer', 'Conifer', 'Conifer', 'Conifer', 'Deciduous')]
  data.table::fwrite(xw, typed)
  build <- function(crosswalk, sv = c('broadleaf_regrown', 'treed')) {
    build_species_year(
      k$grids,
      c(2015L, 2024L),
      2021L,
      k$events,
      crosswalk,
      c('Pice_spp', 'Abie_las'),
      regrowth_test,
      c(30, 60),
      list('30' = 30),
      k$tf$templates,
      out,
      margin = k$tf$margin,
      stand_values = sv
    )
  }
  row1 <- function(f) {
    v <- terra::values(terra::rast(file.path(out, f)))[1:8, 1]
    v[is.nan(v)] <- NA
    v
  }
  f <- build(typed)
  expect_true(file.path(out, 'stand_share_treed_30m_2021.tif') %in% f)
  expect_true(file.path(out, 'stand_share_cell_broadleaf_regrown_60m_2021.tif') %in% f)
  # treed: regenerating and non-treed cells 0, no VRI missing, the regrown cut treed
  expect_equal(
    row1('stand_share_cell_treed_30m_2021.tif'),
    c(1, 0, 0, 1, 0, NA, 1, 1)
  )
  # the species shares are part of the treed share
  sp <- row1('species_share_cell_Abie_las_30m_2021.tif') +
    row1('species_share_cell_Pice_spp_30m_2021.tif')
  expect_true(all(sp <= row1('stand_share_cell_treed_30m_2021.tif') + 1e-6, na.rm = TRUE))
  # broadleaf: only in the regrown cut; missing elsewhere
  expect_equal(
    row1('stand_share_cell_broadleaf_regrown_30m_2021.tif'),
    c(NA, NA, NA, NA, NA, NA, NA, 0.4)
  )
  b60 <- terra::values(terra::rast(file.path(
    out,
    'stand_share_cell_broadleaf_regrown_60m_2021.tif'
  )))[, 1]
  b60[is.nan(b60)] <- NA
  expect_equal(b60, c(NA, NA, NA, 0.4))
  s <- data.table::fread(file.path(out, 'species_summary_2021.csv'))
  expect_equal(s$regrown_vri, 2)
  expect_equal(s$regrown_untyped_mean, 0)
  # with no types, nothing is broadleaf and the whole regrown stand is untyped
  build(k$crosswalk)
  expect_equal(row1('stand_share_cell_broadleaf_regrown_30m_2021.tif')[8], 0)
  expect_equal(
    data.table::fread(file.path(out, 'species_summary_2021.csv'))$regrown_untyped_mean,
    1
  )
  # the species layers are the same with or without stand values
  sp_with <- terra::values(terra::rast(file.path(out, 'species_share_cell_Abie_las_30m_2021.tif')))
  f0 <- build(k$crosswalk, character())
  expect_false(any(grepl('stand_share', f0)))
  expect_equal(
    terra::values(terra::rast(file.path(out, 'species_share_cell_Abie_las_30m_2021.tif'))),
    sp_with
  )
  expect_error(build(typed, 'conifer'), 'must be among broadleaf_regrown, treed')
  # polygon values: treed counts every code, broadleaf the "Deciduous" ones
  pv <- vri_polygon_values(tab, read_species_crosswalk(typed), 'Abie_las')
  i <- which(tab$FEATURE_ID == 108)
  expect_equal(unname(pv$stand[i, ]), c(1, 0.4, 0))
  expect_equal(unname(pv$stand[tab$FEATURE_ID == 105, ]), c(0, 0, 0)) # non-treed
})

test_that('photo_keep_types limits the standing-forest rule to some event types', {
  dir <- withr::local_tempdir()
  k <- species_case(dir)
  out <- file.path(dir, 'out')
  build_species_year(
    k$grids,
    c(2015L, 2024L),
    2018L,
    k$events,
    k$crosswalk,
    c('Pice_spp', 'Abie_las'),
    c(regrowth_test, list(photo_keep_types = 'harvest')),
    30,
    list(),
    k$tf$templates,
    out,
    margin = k$tf$margin
  )
  v <- terra::values(terra::rast(file.path(out, 'species_share_cell_Abie_las_30m_2018.tif')))[
    1:8,
    1
  ]
  v[is.nan(v)] <- NA
  # column 4 (burned 2005, photographed 2019, stand from 1950) is now regenerating
  expect_equal(v, c(0.6, 0.7, 0, 0, 0, NA, 0.7, 0), tolerance = 1e-6)
  s <- data.table::fread(file.path(out, 'species_summary_2018.csv'))
  expect_equal(s$standing_after_event, 0)
  expect_equal(s$regen_fire, 2)

  expect_equal(photo_keep_types(list()), c('fire', 'harvest'))
  expect_equal(photo_keep_types(list(photo_keep_types = list())), character(0))
  expect_error(photo_keep_types(list(photo_keep_types = 'insect')), 'insect')
})

test_that('a stand photographed after a fire but not older than it is regenerating', {
  dir <- withr::local_tempdir()
  k <- species_case(dir)
  # stand age at 2025 of 22 years: started 2003, after the 2005 fire minus the margin
  tab <- nanoparquet::read_parquet(k$grids[[2]][2])
  tab$PROJ_AGE_1[tab$FEATURE_ID == 104] <- 22L
  nanoparquet::write_parquet(tab, k$grids[[2]][2])
  out <- file.path(dir, 'out')
  build_species_year(
    k$grids,
    c(2015L, 2024L),
    2018L,
    k$events,
    k$crosswalk,
    'Abie_las',
    regrowth_test,
    30,
    list(),
    k$tf$templates,
    out,
    margin = k$tf$margin
  )
  v <- terra::values(terra::rast(file.path(out, 'species_share_cell_Abie_las_30m_2018.tif')))
  expect_equal(unname(v[4, 1]), 0)
  expect_equal(data.table::fread(file.path(out, 'species_summary_2018.csv'))$regen_fire, 2)
})

test_that('vri_polygon_values splits a code by BEC zone and drops unmodelled codes', {
  dir <- withr::local_tempdir()
  xw <- read_species_crosswalk(species_crosswalk_file(dir))
  expect_false('ABIE_LAS' %in% xw$code) # SCANFI rows left out
  tab <- species_polys(
    1:5,
    50,
    40,
    2010L,
    80L,
    zone = c('ICH', 'MH', 'ESSF', 'ESSF', 'ESSF'),
    sub = c('mw', NA, 'wc', 'vc', 'mm')
  )
  tab$SPECIES_CD_1 <- c('H', 'H', 'DR', 'H', 'H')
  tab$SPECIES_CD_1[3] <- 'DR'
  sp <- c('Abie_las', 'Pice_spp', 'Tsug_het', 'Tsug_mer')
  expect_error(vri_polygon_values(tab, xw, sp), 'no row .* H \\(ESSFMM\\)')
  tab$BEC_SUBZONE[5] <- 'wc'
  pv <- vri_polygon_values(tab, xw, sp)
  expect_equal(unname(pv$values[, 'Tsug_het']), c(0.5, 0, 0, 0, 0.5)) # by zone, or subzone
  expect_equal(unname(pv$values[2, 1:4]), c(0, 0.5, 0, 0.5)) # MH: mountain hemlock + spruce
  expect_equal(unname(pv$values[4, 1:4]), c(0, 0.5, 0, 0.5)) # ESSFvc: mountain hemlock
  expect_equal(unname(pv$values[3, 1:4]), c(0, 0.5, 0, 0)) # red alder not modelled
  expect_equal(pv$origin, rep(1945L, 5))

  tab <- tab[1:3, ]
  tab$BEC_ZONE_CODE[1] <- 'BWBS'
  expect_error(vri_polygon_values(tab, xw, 'Abie_las'), 'no row .* H \\(BWBSMW\\)')
  tab$SPECIES_CD_1[1] <- 'ZZ'
  expect_error(vri_polygon_values(tab, xw, 'Abie_las'), 'lacks these VRI codes: ZZ')
  xw2 <- rbind(
    xw,
    data.table::data.table(code = 'H', model_species = 'Tsug_het', bec_zone = 'MH', type = NA)
  )
  tab$BEC_SUBZONE[2] <- NA
  tab$SPECIES_CD_1[1] <- 'BL'
  expect_error(vri_polygon_values(tab, xw2, 'Abie_las'), 'more than one row for: H \\(MH\\)')
})

test_that('regrowth_years reads the row for the cover, and stops without one', {
  expect_equal(regrowth_years(regrowth_test), c(fire = 25L, harvest = 20L))
  expect_error(
    regrowth_years(modifyList(regrowth_test, list(regen_cover_pct = 15))),
    'no entry for regen_cover_pct 15'
  )
  bad <- regrowth_test
  bad$years_to_cover <- list('25' = list(harvest = 20))
  expect_error(regrowth_years(bad), 'needs harvest and fire')
})

test_that('targets_species: none without species rows; settings, events and layer targets with', {
  nm <- function(x) purrr::map_chr(unlist(x, recursive = TRUE), function(t) t$settings$name)
  cfg <- list(
    landscape = list(
      species = list(
        source = 'vri',
        crosswalk = 'config/species_crosswalk.csv',
        window_m = list('240' = 500),
        vri = list(releases = list(list(year = 2016, url = 'a'), list(year = 2025, url = 'b')))
      )
    )
  )
  built <- data.table::data.table(
    name = c('fir', 'fir_cell'),
    build = c('species_share', 'species_crown'),
    class = 'Abie_las',
    resolution = c(240, 30),
    first_year = 2017L,
    last_year = 2022L,
    yearly = TRUE
  )
  expect_equal(targets_species(built[0], cfg), list())
  t <- targets_species(built, cfg)
  expect_true(all(c('species_files', 'layer_files_fir', 'layer_files_fir_cell') %in% nm(t)))
  # the events and regrowth settings come from targets_events(), shared with forest age
  expect_equal(targets_events(FALSE), list())
  expect_equal(nm(targets_events(TRUE)), c('cfg_regrowth', 'cfg_events', 'disturb_events'))
  cmd <- function(name) {
    deparse(
      purrr::keep(unlist(t, recursive = TRUE), function(x) x$settings$name == name)[[
        1
      ]]$command$expr
    )
  }
  expect_match(
    paste(cmd('species_files'), collapse = ''),
    'list(vri_grid_2016, vri_grid_2025)',
    fixed = TRUE
  )
  expect_match(
    paste(cmd('layer_files_fir'), collapse = ''),
    '"species_share_Abie_las"',
    fixed = TRUE
  )
  # no moving window at 30 m: the cell values
  expect_match(
    paste(cmd('layer_files_fir_cell'), collapse = ''),
    '"species_crown_cell_Abie_las"',
    fixed = TRUE
  )
  expect_false(grepl('harvest_classes', paste(cmd('species_files'), collapse = '')))
  # harvest class rows: built in the same pass, only with species rows
  hc <- data.table::data.table(
    name = c('regen', 'regrown_cell', 'regen_age'),
    build = c('harvest_class', 'harvest_class_cell', 'harvest_class_age'),
    class = c('regen', 'regrown', 'regen'),
    resolution = c(240, 30, 240),
    first_year = 2017L,
    last_year = 2022L,
    yearly = TRUE
  )
  expect_equal(targets_species(hc, cfg), list())
  t <- targets_species(rbind(built, hc), cfg)
  expect_match(
    paste(cmd('species_files'), collapse = ''),
    'harvest_classes = c\\("regen", +"regrown" *\\)'
  )
  expect_match(paste(cmd('species_files'), collapse = ''), 'harvest_ages = "regen"', fixed = TRUE)
  expect_match(
    paste(cmd('layer_files_regen_age'), collapse = ''),
    '"harvest_class_age_regen"',
    fixed = TRUE
  )
  expect_match(
    paste(cmd('layer_files_regen'), collapse = ''),
    '"harvest_class_regen"',
    fixed = TRUE
  )
  expect_match(
    paste(cmd('layer_files_regrown_cell'), collapse = ''),
    '"harvest_class_cell_regrown"',
    fixed = TRUE
  ) # stand rows: built in the same pass, only with species rows
  st <- data.table::data.table(
    name = c('treed', 'bl_regrown_cell'),
    build = c('stand_share', 'stand_share_cell'),
    class = c('treed', 'broadleaf_regrown'),
    resolution = c(240, 30),
    first_year = 2017L,
    last_year = 2022L,
    yearly = TRUE
  )
  expect_equal(targets_species(st, cfg), list())
  t <- targets_species(rbind(built, st), cfg)
  expect_match(
    paste(cmd('species_files'), collapse = ''),
    'stand_values = c\\("broadleaf_regrown", +"treed" *\\)'
  )
  expect_match(paste(cmd('layer_files_treed'), collapse = ''), '"stand_share_treed"', fixed = TRUE)
  expect_match(
    paste(cmd('layer_files_bl_regrown_cell'), collapse = ''),
    '"stand_share_cell_broadleaf_regrown"',
    fixed = TRUE
  )
})

# Stand age from the same releases and events (see species_case): release 2015 dates every
# stand to 1916 (photo 2010), release 2024 to 1950 (photos 1999, column 4: 2019)
test_that('forest age from VRI follows events, releases, kept stands and the fallback', {
  skip_if_not(
    requireNamespace('forestInputs', quietly = TRUE) &&
      exists('standAgeFromEvents', asNamespace('forestInputs')),
    'forestInputs with standAgeFromEvents() is not installed'
  )
  dir <- withr::local_tempdir()
  k <- species_case(dir)
  fb <- terra::rast(k$tf$templates[1])
  terra::values(fb) <- 40L # a fallback map of 2015: every stand from 1975
  fb_file <- file.path(dir, 'fallback_2015.tif')
  terra::writeRaster(fb, fb_file)
  out <- file.path(dir, 'age')
  build <- function(year, regrowth, fallback = fb_file) {
    build_forest_age_vri_year(
      k$grids,
      c(2015L, 2024L),
      year,
      k$events,
      fallback_maps = fallback,
      fallback_years = if (length(fallback)) 2015L,
      regrowth = regrowth,
      resolutions = c(30, 60),
      templates = k$tf$templates,
      out_dir = out,
      margin = k$tf$margin
    )
  }
  row1 <- function(f) terra::values(terra::rast(f))[1:8, 1]

  harvest_only <- c(regrowth_test, list(photo_keep_types = 'harvest'))
  f <- build(2018L, harvest_only)
  expect_true(file.path(out, 'forest_age_60m_2018.tif') %in% f)
  # 1 VRI 2024; 2 VRI 2015 (cut 2020 later); 3 cut 2010; 4 burned 2005 (kept stand not
  # trusted after fire); 5 non-treed VRI 2024; 6 no VRI -> fallback; 7 VRI 2015; 8 cut 2000
  expect_equal(row1(file.path(out, 'forest_age_30m_2018.tif')), c(68, 102, 8, 13, 68, 43, 102, 18))
  expect_equal(
    terra::values(terra::rast(file.path(out, 'forest_age_60m_2018.tif')))[, 1],
    c(85, 10.5, 55.5, 60)
  )
  s <- data.table::fread(file.path(out, 'forest_age_summary_2018.csv'))
  expect_equal(s$cells, 16)
  expect_equal(s$disturbance, 6)
  expect_equal(s$inventory, 8)
  expect_equal(s$fallback, 2)
  expect_equal(s$inventoryAfterDisturbance, 0)
  expect_equal(s$unknown, 0)

  # both types (package default): the burned column keeps VRI's 1950 stand
  build(2018L, regrowth_test)
  expect_equal(row1(file.path(out, 'forest_age_30m_2018.tif'))[4], 68)

  # without a fallback, no VRI -> missing; before VRI's origin -> fallback (1975 also after
  # 1949 -> missing), but release 2015 (1916) still holds where the next event picks it
  build(1949L, harvest_only, fallback = NULL)
  v <- row1(file.path(out, 'forest_age_30m_1949.tif'))
  expect_equal(v, c(NA, 33, NA, NA, NA, NA, 33, NA))
  s <- data.table::fread(file.path(out, 'forest_age_summary_1949.csv'))
  expect_equal(s$unknown, 12)
})

test_that('targets_forest_age with source vri: fallback maps, yearly files, layer files', {
  nm <- function(x) purrr::map_chr(unlist(x, recursive = TRUE), function(t) t$settings$name)
  rows <- data.table::data.table(
    name = 'age_90',
    build = 'forest_age',
    class = NA_character_,
    resolution = 90,
    first_year = 2017L,
    last_year = 2022L,
    yearly = TRUE
  )
  rel <- vri_releases(list(
    releases = list(list(year = 2016, url = 'a'), list(year = 2025, url = 'b'))
  ))
  acfg <- list(source = 'vri', vri = list(fallback = 'scanfi'), scanfi = list(years = 2015))
  t <- targets_forest_age(rows, acfg, releases = rel)
  expect_equal(
    nm(t),
    c(
      'cfg_forest_age_map',
      'forest_age_map_years',
      'forest_age_map_file',
      'forest_age_maps',
      'forest_age_years',
      'forest_age_files',
      'layer_files_age_90'
    )
  )
  cmd <- paste(deparse(t[[6]]$command$expr), collapse = '')
  expect_match(cmd, 'list(vri_grid_2016, vri_grid_2025)', fixed = TRUE)
  expect_match(cmd, 'fallback_maps = forest_age_maps', fixed = TRUE)
  expect_match(paste(deparse(t[[1]]$command$expr), collapse = ''), '"scanfi"', fixed = TRUE)
  expect_match(paste(deparse(t[[4]]$command$expr), collapse = ''), '"scanfi"', fixed = TRUE)
  # no fallback: no map targets
  t2 <- targets_forest_age(rows, list(source = 'vri'), releases = rel)
  expect_equal(nm(t2), c('forest_age_years', 'forest_age_files', 'layer_files_age_90'))
  expect_error(targets_forest_age(rows, list(source = 'vri'), releases = rel[0]), 'releases')
  expect_error(
    targets_forest_age(rows, list(source = 'vri', vri = list(fallback = 'nope')), releases = rel),
    'no settings'
  )
})
