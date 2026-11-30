# Several BC VRI releases on the grid, with small made-up polygons

# Made-up VRI-like release: three 100 m squares in a row (IDs 1-3) and one far away (ID 9),
# with the default columns of read_vri_species()
vri_release_file <- function(dir, name = 'vri.gpkg') {
  sq <- function(x0, y0 = 0L) {
    sprintf(
      'POLYGON ((%1$d %3$d, %2$d %3$d, %2$d %4$d, %1$d %4$d, %1$d %3$d))',
      x0,
      x0 + 100L,
      y0,
      y0 + 100L
    )
  }
  v <- sf::st_sf(
    FEATURE_ID = c(1L, 2L, 3L, 9L),
    BCLCS_LEVEL_1 = 'V',
    BCLCS_LEVEL_2 = c('T', 'T', 'N', 'T'),
    CROWN_CLOSURE = c(40L, 60L, NA, 50L),
    PROJ_AGE_1 = c(80L, 120L, NA, 30L),
    PROJECTED_DATE = as.Date('2025-01-01'),
    REFERENCE_YEAR = c(2010L, 2018L, NA, 2020L),
    DATA_SOURCE_AGE_CD = c('1', '9', NA, '25'),
    BEC_ZONE_CODE = 'ESSF',
    BEC_SUBZONE = 'wc',
    SPECIES_CD_1 = c('BL', 'SX', NA, 'PLI'),
    SPECIES_PCT_1 = c(70, 100, NA, 100),
    SPECIES_CD_2 = c('SE', NA, NA, NA),
    SPECIES_PCT_2 = c(30, NA, NA, NA),
    SPECIES_CD_3 = NA_character_,
    SPECIES_PCT_3 = NA_real_,
    SPECIES_CD_4 = NA_character_,
    SPECIES_PCT_4 = NA_real_,
    SPECIES_CD_5 = NA_character_,
    SPECIES_PCT_5 = NA_real_,
    SPECIES_CD_6 = NA_character_,
    SPECIES_PCT_6 = NA_real_,
    geometry = sf::st_as_sfc(c(sq(0L), sq(100L), sq(200L), sq(5000L, 5000L)), crs = 3154)
  )
  f <- file.path(dir, name)
  sf::st_write(v, f, layer = 'VEG_COMP_LYR_R1_POLY', quiet = TRUE)
  f
}
# Template: 10 x 3 cells of 30 m over the three squares
vri_template <- function(dir) {
  r <- terra::rast(xmin = 0, xmax = 300, ymin = 0, ymax = 90, res = 30, crs = 'EPSG:3154')
  terra::values(r) <- 1L
  f <- file.path(dir, 'template.tif')
  terra::writeRaster(r, f)
  f
}
# The template's area as polygons
vri_template_area <- function() {
  terra::vect('POLYGON ((0 0, 300 0, 300 90, 0 90, 0 0))', crs = 'EPSG:3154')
}

test_that('vri_releases lists releases oldest first, with the year each shows', {
  vri <- list(
    releases = list(
      list(year = 2025, url = 'https://x/current/a_2025.gdb.zip'),
      list(year = '2016', path = 'inputs/b.gdb.zip', target_file = 'b.gdb')
    )
  )
  r <- vri_releases(vri)
  expect_equal(r$year, c(2016L, 2025L))
  expect_equal(r$asof, c(2015L, 2024L))
  expect_equal(r$source, c('inputs/b.gdb.zip', 'https://x/current/a_2025.gdb.zip'))
  expect_equal(r$target_file, c('b.gdb', NA))
  expect_equal(vri_releases(c(vri, asof_lag = 0))$asof, c(2016L, 2025L))
  expect_equal(nrow(vri_releases(list(releases = list()))), 0)
  expect_equal(nrow(vri_releases(NULL)), 0)
})

test_that('vri_releases stops on a missing year or source, a year listed twice, a bad lag', {
  expect_error(vri_releases(list(releases = list(list(url = 'u')))), 'needs a year')
  expect_error(vri_releases(list(releases = list(list(year = 2016)))), 'needs an input')
  two <- list(list(year = 2016, url = 'a'), list(year = 2016, url = 'b'))
  expect_error(vri_releases(list(releases = two)), 'listed twice: 2016')
  expect_error(
    vri_releases(list(releases = two[1], asof_lag = -1)),
    'asof_lag'
  )
})

test_that('a release given by input gets its inputs-table row, package or project', {
  tab <- read_inputs_table(system.file('extdata', 'inputs_default.csv', package = 'hsaCEtool'))
  pf <- file.path(withr::local_tempdir(), 'inputs.csv')
  writeLines(
    c('name,url,access', 'vri_r1_2016,https://x/2016/VEG_COMP_LYR_R1_POLY1_2016.gdb.zip,public'),
    pf
  )
  proj <- read_inputs_table(pf)
  tab <- merge_inputs_tables(tab, proj)
  cfg <- list(
    landscape = list(
      species = list(
        vri = list(
          releases = list(
            list(year = 2025, input = 'vri_r1'),
            list(year = 2016, input = 'vri_r1_2016')
          )
        )
      )
    )
  )
  r <- vri_releases(apply_inputs_table(cfg, tab)$landscape$species$vri)
  expect_equal(r$source[1], 'https://x/2016/VEG_COMP_LYR_R1_POLY1_2016.gdb.zip')
  expect_true(is.na(r$target_file[1])) # found from the zip
  expect_match(r$source[2], '/current/VEG_COMP_LYR_R1_POLY_2025\\.gdb\\.zip$')
  expect_equal(r$target_file[2], 'VEG_COMP_LYR_R1_POLY_2025.gdb')
})

test_that('read_vri_species finds the file inside a zip named differently', {
  dir <- withr::local_tempdir()
  f <- vri_release_file(dir, 'inner.gpkg')
  z <- file.path(dir, 'release_2016.zip')
  withr::with_dir(dir, utils::zip(basename(z), 'inner.gpkg', flags = '-q'))
  out <- read_vri_species(z, vri_template_area(), file.path(dir, 'v.gpkg'))
  expect_setequal(sf::st_read(out, quiet = TRUE)$FEATURE_ID, 1:3)
})

test_that('read_vri_species stops naming the columns a source lacks', {
  dir <- withr::local_tempdir()
  f <- vri_release_file(dir)
  expect_error(
    read_vri_species(
      f,
      vri_template_area(),
      file.path(dir, 'v.gpkg'),
      columns = c('FEATURE_ID', 'NOPE'),
      release = 2016
    ),
    'release 2016.*NOPE'
  )
})

test_that('download_vri tries the year folder when current/ no longer answers', {
  dir <- withr::local_tempdir()
  got <- character()
  local_mocked_bindings(
    url_answers = function(url) !grepl('/current/', url, fixed = TRUE),
    download_parallel = function(url, dest, ...) {
      got <<- url
      writeLines('x', dest)
    }
  )
  dest <- file.path(dir, 'a_2025.gdb.zip')
  download_vri('https://x/data/current/a_2025.gdb.zip', dest, 2025)
  expect_equal(got, 'https://x/data/2025/a_2025.gdb.zip')
  expect_true(file.exists(dest))
})

test_that('download_vri stops, downloading nothing, when no address answers', {
  dir <- withr::local_tempdir()
  local_mocked_bindings(
    url_answers = function(url) FALSE,
    download_parallel = function(url, dest, ...) stop('should not download')
  )
  dest <- file.path(dir, 'a_2025.gdb.zip')
  expect_error(
    download_vri('https://x/data/current/a_2025.gdb.zip', dest, 2025),
    'release 2025 at .*current.* or .*/2025/'
  )
  expect_false(file.exists(dest))
})

test_that('read_vri_release reads the polygons over the template', {
  dir <- withr::local_tempdir()
  out <- read_vri_release(
    vri_release_file(dir),
    2016,
    vri_template(dir),
    file.path(dir, 'p.gpkg')
  )
  v <- sf::st_read(out, quiet = TRUE)
  expect_setequal(v$FEATURE_ID, 1:3)
  expect_true(all(c('REFERENCE_YEAR', 'DATA_SOURCE_AGE_CD', 'BEC_ZONE_CODE') %in% names(v)))
})

test_that('vri_release_grid writes polygon IDs by cell centre and their attributes', {
  dir <- withr::local_tempdir()
  tf <- vri_template(dir)
  # all four polygons, so the far one must be left out of the table
  out <- vri_release_grid(vri_release_file(dir), 2016, tf, file.path(dir, 'grid'))
  expect_equal(basename(out), c('vri_2016_id.tif', 'vri_2016_polygons.parquet'))
  id <- terra::rast(out[1])
  expect_true(terra::compareGeom(id, terra::rast(tf), stopOnError = FALSE))
  # cell centres at 15, 45, ..., 285: x < 100 in polygon 1, 100-200 in 2, over 200 in 3
  expect_equal(
    as.vector(table(terra::values(id))),
    c(9L, 12L, 9L)
  )
  tab <- nanoparquet::read_parquet(out[2])
  expect_equal(tab$FEATURE_ID, 1:3)
  expect_equal(tab$SPECIES_CD_1[1:2], c('BL', 'SX'))
  expect_false('geom' %in% names(tab))
})

test_that('vri_release_grid stops on repeated polygon IDs', {
  dir <- withr::local_tempdir()
  f <- vri_release_file(dir)
  v <- sf::st_read(f, quiet = TRUE)
  v$FEATURE_ID[2] <- 1L
  sf::st_write(v, f, layer = 'VEG_COMP_LYR_R1_POLY', append = FALSE, quiet = TRUE)
  expect_error(vri_release_grid(f, 2016, vri_template(dir), dir), 'FEATURE_ID')
})

test_that('targets_vri_releases: two targets per release, named by year; none without', {
  nm <- function(x) purrr::map_chr(unlist(x, recursive = TRUE), function(t) t$settings$name)
  rel <- vri_releases(list(
    releases = list(list(year = 2016, url = 'a.gdb.zip'), list(year = 2025, url = 'b.gdb.zip'))
  ))
  expect_setequal(
    nm(targets_vri_releases(rel)),
    c('vri_polygons_2016', 'vri_polygons_2025', 'vri_grid_2016', 'vri_grid_2025')
  )
  expect_equal(targets_vri_releases(vri_releases(list())), list())
})
