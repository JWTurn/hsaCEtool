# upload_models() helpers, with made-up fits (no Drive access)

test_that('models to upload come from upload: true or the names given', {
  mods <- list(
    a = list(upload = TRUE),
    b = list(),
    c = list(upload = TRUE, fit = TRUE),
    d = list(fit = FALSE)
  )
  expect_equal(models_to_upload(mods), c('a', 'c'))
  expect_equal(models_to_upload(mods, 'b'), 'b')
  expect_error(models_to_upload(mods, c('a', 'z')), 'Not models in the settings: z')
  expect_error(models_to_upload(mods, 'd'), 'fit: false have no fit to upload: d')
  expect_error(models_to_upload(list(b = list())), 'No models to upload')
})

test_that('fits with positions, times or real animal IDs are not shared', {
  ok <- list(frame = data.frame(case_ = c(TRUE, FALSE), id = c('A0001', 'A0002'), year = 2020))
  expect_true(check_fit_shareable(ok, 'm'))
  expect_error(
    check_fit_shareable(list(frame = cbind(ok$frame, t1_ = Sys.time())), 'm'),
    'm: the fit holds positions or times \\(t1_\\)'
  )
  real <- ok
  real$frame$id <- c('A0001', 'caribou7')
  expect_error(check_fit_shareable(real, 'm'), 'animal IDs that are not codes')
})

test_that('a model is zipped as its fit and its coefficient tables', {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, paste0('m_', c('fixed', 'random'), '.csv'))
  for (f in csv) {
    writeLines('term,estimate', f)
  }
  zips <- write_model_zips(
    list(frame = data.frame(id = 'A0001')),
    csv,
    'm',
    'TEST',
    file.path(dir, 'up')
  )
  expect_equal(names(zips), c('fit', 'coefs'))
  expect_equal(basename(zips), c('TEST_model_fit_m.zip', 'TEST_model_m.zip'))
  expect_equal(utils::unzip(zips[['fit']], list = TRUE)$Name, 'TEST_model_fit_m.rds')
  expect_setequal(utils::unzip(zips[['coefs']], list = TRUE)$Name, basename(csv))
})

test_that('only the coefficient zip is written when the fit is not sent', {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, c('m_fixed.csv', 'm_fill.csv'))
  for (f in csv) {
    writeLines('a,b', f)
  }
  zips <- write_model_zips(NULL, csv, 'm', 'TEST', file.path(dir, 'up'), 'coefs')
  expect_equal(names(zips), 'coefs')
  expect_false(file.exists(file.path(dir, 'up', 'TEST_model_fit_m.zip')))
  expect_setequal(utils::unzip(zips[['coefs']], list = TRUE)$Name, basename(csv))
})

test_that('only the zips that changed since the last upload are sent', {
  dir <- withr::local_tempdir()
  file <- file.path(dir, 'uploaded_models.csv')
  rec <- read_upload_record(file)
  expect_equal(nrow(rec), 0)
  h <- c(fit = 'f1', coefs = 'c1', fill = 'l1')
  expect_equal(zips_to_upload(rec, 'm', h), c('fit', 'coefs'))
  data.table::fwrite(
    data.table(
      model = 'm',
      fit_hash = 'f1',
      coefs_hash = 'c1',
      fill_hash = 'l1',
      fit_id = 'x',
      coefs_id = 'y',
      uploaded = '2026-11-06'
    ),
    file
  )
  rec <- read_upload_record(file)
  expect_equal(zips_to_upload(rec, 'm', h), character())
  expect_equal(zips_to_upload(rec, 'm', h, force = TRUE), c('fit', 'coefs'))
  expect_equal(zips_to_upload(rec, 'm', c(fit = 'f2', coefs = 'c1', fill = 'l1')), 'fit')
  expect_equal(zips_to_upload(rec, 'm', c(fit = 'f1', coefs = 'c2', fill = 'l1')), 'coefs')
  expect_equal(zips_to_upload(rec, 'm', c(fit = 'f1', coefs = 'c1', fill = 'l2')), 'coefs')
  expect_equal(
    zips_to_upload(rec, 'm', c(fit = 'f2', coefs = 'c2', fill = 'l1')),
    c('fit', 'coefs')
  )
  expect_equal(zips_to_upload(rec, 'other', h), c('fit', 'coefs'))
})

test_that('a record from before fill rules sends the coefficient zip once', {
  dir <- withr::local_tempdir()
  file <- file.path(dir, 'uploaded_models.csv')
  data.table::fwrite(
    data.table(
      model = 'm',
      fit_hash = 'f1',
      coefs_hash = 'c1',
      fit_id = 'x',
      coefs_id = 'y',
      uploaded = '2026-11-06'
    ),
    file
  )
  rec <- read_upload_record(file)
  expect_equal(rec$fill_hash, '')
  expect_equal(zips_to_upload(rec, 'm', c(fit = 'f1', coefs = 'c1', fill = 'l1')), 'coefs')
  # a model with no fill rules built is unchanged
  expect_equal(zips_to_upload(rec, 'm', c(fit = 'f1', coefs = 'c1', fill = '')), character())
})
