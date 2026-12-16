# Fill rules for maps (model_fill_table()), with a made-up layer index

toy_index <- function() {
  data.table::data.table(
    name = c('fire_90', 'harv_90', 'forest_age_90', 'ts_harv_regen_90', 'prop_rock_4950'),
    time_since = c(TRUE, TRUE, FALSE, FALSE, FALSE),
    ts_nodata = c(200, NA, NA, NA, NA)
  )
}

toy_formula <- paste(
  'case_ ~ -1 + I(log((sl_ + 1)/1000)) + I(log(ts_fire_90_end + 1)) +',
  'I(log(ts_harv_90_end + 1)) + I((forest_age_90_end - 180)/100) + forest_age_90_end_na +',
  'I(log(ts_harv_regen_90_end + 1)) + prop_rock_4950_start + (1 | indiv_step_id)'
)

test_that('model_fill_table() lists time since and na_fill, in the order filled', {
  fill <- model_fill_table(
    toy_formula,
    list(forest_age_90_end = 180, ts_harv_regen_90_end = 0),
    toy_index()
  )
  expect_identical(
    fill$covariate,
    c('ts_fire_90_end', 'forest_age_90_end', 'ts_harv_regen_90_end')
  )
  expect_identical(fill$layer, c('ts_fire_90', 'forest_age_90', 'ts_harv_regen_90'))
  expect_identical(fill$value, c(200, 180, 0))
  expect_identical(fill$indicator, c(NA, 'forest_age_90_end_na', 'ts_harv_regen_90_end_na'))
  expect_identical(fill$source, c('ts_nodata', 'na_fill', 'na_fill'))
})

test_that('model_fill_table() leaves out time since with no ts_nodata, and a built ts_ layer', {
  fill <- model_fill_table(toy_formula, NULL, toy_index())
  # ts_harv_90: harv_90 has no ts_nodata; ts_harv_regen_90 is a layer of its own
  expect_identical(fill$covariate, 'ts_fire_90_end')
})

test_that('model_fill_table() gives an empty table for a model that fills nothing', {
  fill <- model_fill_table('case_ ~ -1 + prop_rock_4950_start', NULL, toy_index())
  expect_identical(nrow(fill), 0L)
  expect_named(fill, c('covariate', 'layer', 'value', 'indicator', 'source'))
})

test_that('write_model_fill() writes <name>_fill.csv that reads back the same', {
  dir <- withr::local_tempdir()
  fill <- model_fill_table(toy_formula, list(forest_age_90_end = 180), toy_index())
  f <- write_model_fill(fill, 'm1', dir)
  expect_identical(basename(f), 'm1_fill.csv')
  back <- data.table::fread(f)
  expect_identical(back$covariate, fill$covariate)
  expect_equal(back$value, fill$value)
})
