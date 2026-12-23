test_that("calc_waterstressindex works", {
  expect_equal(
    calc_waterstressindex(
      B_HELP_WENR= c('gMn25C','bMn15A','gMn25C','bMn15A','gMn25C','bMn15A'),
      B_LU_BRP = c(3732,265,258,172,343,2709),
      B_GWL_CLASS = c('IV','V','III','II','VI','IV')
    ),
    expected = c(5,7,0,0,0,5),
    tolerance = .1
  )
})

test_that("ind_waterstressindex works", {
  expect_equal(
    ind_waterstressindex(
      D_WSI = c(5,9,0,0,0,5)
    ),
    expected = (100-c(5,9,0,0,0,5))/100,
    tolerance = .1
  )
})

test_that("calc_waterstressindex works with groundwater classes with suffixes and or prefixes", {
  expect_equal(
    calc_waterstressindex(
      B_HELP_WENR= c('gMn25C','bMn15A','gMn25C','bMn15A','gMn25C','bMn15A'),
      B_LU_BRP = c(3732,265,258,172,343,2709),
      B_GWL_CLASS = c('IVu','Va','IIIb','IIb','VI','IV')
    ),
    expected = c(5,7,0,0,0,5),
    tolerance = .1
  )
})

test_that("calc_waterstressindex assigns waterstress for sugar beet crops", {
  expect_equal(
    calc_waterstressindex(
      B_HELP_WENR = c('gMn25C', 'bMn15A', 'gMn25C', 'bMn15A', 'gMn25C'),
      B_LU_BRP = c(256, 257, 2651, 2741, 2742),
      B_GWL_CLASS = c('IV', 'V', 'IV', 'V', 'IV')
    ),
    expected = c(5.0, 14.5, 5.0, 14.5, 5.0),
    tolerance = .1
  )
  expect_equal(
    calc_waterstressindex(
      B_HELP_WENR = c('gMn25C', 'bMn15A'),
      B_LU_BRP = c(256, 257),
      B_GWL_CLASS = c('IV', 'V'),
      WSI = 'droughtstress'
    ),
    expected = c(0, 1),
    tolerance = .1
  )
  expect_equal(
    calc_waterstressindex(
      B_HELP_WENR = c('gMn25C', 'bMn15A'),
      B_LU_BRP = c(256, 257),
      B_GWL_CLASS = c('IV', 'V'),
      WSI = 'wetnessstress'
    ),
    expected = c(5, 14),
    tolerance = .1
  )
})
