# test-special.R - Tests for the special-purpose plots in R/special.R

data(ple4)
data(nsher)

# -- plotLengths {{{
iak <- invALK(FLPar(linf=42, k=2.1, t0=0.1), age=1:10)
les <- lenSamples(catch.n(ple4)[, 1:10], iak)
units(les) <- "cm"

test_that("plotLengths returns a ggplot for each direction and block", {

  expect_s3_class(plotLengths(les), "ggplot")
  expect_s3_class(plotLengths(les, direction="vertical"), "ggplot")
  expect_s3_class(plotLengths(les, block="decade"), "ggplot")
  expect_s3_class(plotLengths(les, direction="vertical", block="decade"),
    "ggplot")

})

test_that("plotLengths rejects unknown direction and block", {

  expect_error(plotLengths(les, direction="diagonal"))
  expect_error(plotLengths(les, block="century"))

})

test_that("plotLengths facets by year in horizontal layout", {

  p <- plotLengths(les)
  expect_s3_class(p$facet, "FacetGrid")
  expect_true("year" %in% names(p$facet$params$cols))

}) # }}}

# -- plotRatios {{{
test_that("plotRatios returns a ggplot", {

  expect_s3_class(plotRatios(catch.n(ple4)), "ggplot")

}) # }}}

# -- cohcorrplot {{{
test_that("cohcorrplot works on an FLQuant", {

  expect_s3_class(cohcorrplot(catch.n(ple4)), "ggplot")

}) # }}}

# -- plotRunstest {{{
test_that("plotRunstest works on fitted and observed FLQuants", {

  p <- plotRunstest(fitted(nsher), rec(nsher))
  expect_s3_class(p, "ggplot")

}) # }}}

# -- plotKobe {{{
test_that("plotKobe returns a ggplot with the default and custom metrics", {

  expect_s3_class(plotKobe(ple4, refpts=FLPar(FMSY=0.28, SBMSY=555000)),
    "ggplot")
  expect_s3_class(plotKobe(ple4, refpts=FLPar(FMSY=0.28, SB0=8e5),
    X=SB/SB[0]~ssb/SB0), "ggplot")

}) # }}}
