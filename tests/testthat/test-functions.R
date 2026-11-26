# test-functions.R - Tests for helper functions in R/functions.R

# -- human_numbers {{{
test_that("human_numbers abbreviates magnitudes", {

  expect_equal(human_numbers(c(500, 2500, -2.5e6, 3e9, 4e12)),
    c("500", "2.5k", "-2.5m", "3bn", "4tn"))

  # NA gives a dash
  expect_equal(human_numbers(NA), "-")

}) # }}}

# -- integer_breaks {{{
test_that("integer_breaks returns whole-number breaks", {

  brks <- integer_breaks()(c(0, 100))
  expect_true(all(brks == floor(brks)))
  expect_equal(as.numeric(brks), c(0, 20, 40, 60, 80, 100))

}) # }}}

# -- format_label_flqs {{{
test_that("format_label_flqs builds expressions with units", {

  lab <- format_label_flqs(c(a="kg", b="NA", c="m", d="1000"),
    c("a", "b", "c", "d"))
  res <- lab(list(qname=c("a", "b", "c", "d")))[[1]]

  # 'NA' and dropped units ('m') leave just the name
  expect_equal(as.character(res[[1]]), "a ~ (kg)")
  expect_equal(as.character(res[[2]]), "b")
  expect_equal(as.character(res[[3]]), "c")
  expect_equal(as.character(res[[4]]), "d ~ (1000)")

}) # }}}

# -- eqlabel and modlabel {{{
data(nsher)

srs <- FLSRs(sapply(c('segreg', 'bevholt'), function(x) {
  y <- nsher
  model(y) <- x
  invisible(capture.output(r <- suppressWarnings(fmle(y))))
  return(r)
}))

test_that("eqlabel returns one parsed expression per model", {

  labs <- eqlabel(model=lapply(srs, model), param=lapply(srs, params))
  expect_named(labs, c("segreg", "bevholt"))
  expect_true(all(vapply(labs, is.expression, logical(1))))
  expect_match(deparse(labs$bevholt[[1]]), "%~%", fixed=TRUE)

})

test_that("modlabel returns model name and parameter values", {

  labs <- modlabel(model=lapply(srs, model), param=lapply(srs, params))
  expect_named(labs, c("segreg", "bevholt"))
  expect_match(as.character(labs[["segreg"]]), "segreg")
  expect_match(as.character(labs[["bevholt"]]), "bevholt")

}) # }}}

# -- .splitformula {{{
test_that(".splitformula separates lhs and rhs", {

  f <- .splitformula(y ~ x + z)
  expect_equal(format(f$lhs), "y")
  expect_equal(format(f$rhs), "x + z")

  g <- .splitformula(~ x)
  expect_null(g$lhs)
  expect_equal(format(g$rhs), "x")

}) # }}}

# -- left_strips {{{
test_that("left_strips moves row strips to the left and keeps free scales", {

  data(ple4)
  p <- plot(ple4)
  p2 <- left_strips(p)

  expect_s3_class(p2, "ggplot")
  expect_true(p2$facet$params$free$y)
  expect_equal(p2$facet$params$switch, "y")

  # A plot that is not a facet_grid is rejected
  expect_error(left_strips(ggplot2::ggplot()), "facet_grid")

}) # }}}
