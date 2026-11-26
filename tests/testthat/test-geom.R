# test-geom.R - Tests for geoms and stats in R/geom.R

data(ple4)

# -- geom_flquantiles {{{
test_that("geom_flquantiles computes quantiles across iters", {

  # every year holds values 1 to 9 across iters, so the median is 5
  flq <- FLQuant(rep(1:9, each=9), dim=c(1, 9, 1, 1, 1, 9),
    dimnames=list(age=1, year=1:9, iter=1:9))
  p <- ggplot(flq, aes(x=year, y=data)) +
    geom_flquantiles(probs=0.50)

  b <- ggplot_build(p)$data[[1]]
  expect_equal(unique(b$y), 5)

})

test_that("geom_flquantiles draws ribbons for paired probs", {

  p <- ggplot(catch.n(ple4), aes(x=year, y=data)) +
    geom_flquantiles(probs=c(0.10, 0.50, 0.90))
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot_build(p))

}) # }}}

# -- geom_flpar {{{
test_that("geom_flpar adds a horizontal line at the parameter value", {

  p <- plot(ssb(ple4)) + geom_flpar(data=FLPar(Blim=300000), x=1960)
  b <- ggplot_build(p)
  hline <- b$data[[length(b$data)]]
  expect_true(any(hline$yintercept == 300000) || any(hline$y == 300000))

}) # }}}

# -- geom_worm {{{
test_that("geom_worm adds lines for the requested iters", {

  x <- FLQuant(rnorm(40, 10, 1), dim=c(1, 4, 1, 1, 1, 10),
    dimnames=list(age=1, year=2000:2003, iter=1:10))
  p <- plot(x) + geom_worm(data=iter(x, 1:4))
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot_build(p))

}) # }}}
