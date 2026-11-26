# test-ggplot.R - Tests for the ggplot() methods in R/ggplot.R

data(ple4)

# -- FLQuant {{{
test_that("ggplot(FLQuant) returns a ggplot with a data.frame", {

  p <- ggplot(catch.n(ple4), aes(x=year, y=data))
  expect_s3_class(p, "ggplot")
  expect_s3_class(p$data, "data.frame")
  expect_true(all(c("year", "age", "data") %in% names(p$data)))

}) # }}}

# -- FLQuants {{{
test_that("ggplot(FLQuants) stacks all FLQuants with a qname column", {

  flqs <- FLQuants(catch=catch(ple4), ssb=ssb(ple4))
  p <- ggplot(flqs, aes(x=year, y=data))
  expect_true("qname" %in% names(p$data))
  expect_setequal(unique(p$data$qname), c("catch", "ssb"))

}) # }}}

# -- FLPar {{{
test_that("ggplot(FLPar) returns the parameters as rows", {

  par <- FLPar(alpha=1:3, beta=4:6)
  p <- ggplot(par, aes(x=data))
  expect_s3_class(p, "ggplot")
  expect_true("params" %in% names(p$data))
  expect_setequal(as.character(unique(p$data$params)), c("alpha", "beta"))

}) # }}}
