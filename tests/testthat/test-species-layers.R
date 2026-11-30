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
  xw2 <- rbind(xw, data.table::data.table(code = 'H', model_species = 'Tsug_het', bec_zone = 'MH'))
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
  expect_true(all(
    c('disturb_events', 'species_files', 'layer_files_fir', 'layer_files_fir_cell') %in% nm(t)
  ))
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
})
