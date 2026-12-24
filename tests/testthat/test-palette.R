# test-palette.R - DESC
# ~/Projects/FLR/code/ggplotFL/tests/testthat/test-palette.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

# TEST: scale_unit {{{

test_that("scale_colour_unit draws only unit-less lines in black", {

  data(ple4)
  
  # PLOT w/catches
  p <- plot(ple4, metrics = list(R = rec, SSB = ssb, C = catches, F = fbar)) +
    scale_colour_unit()

  # ERXTRACT line layer
  d <- layer_data(p, 1)
  panels <- ggplot_build(p)$layout$layout
  qname <- as.character(panels$qname[match(d$PANEL, panels$PANEL)])

  # CHECK all four panels have data
  expect_setequal(unique(qname), c("R", "SSB", "C", "F"))

  # CHECK line colour
  expect_true(all(d$colour[qname != "C"] == "black"))
  expect_false(any(d$colour[qname == "C"] == "black"))
  expect_length(unique(d$colour[qname == "C"]), 3)
})
# }}}7)

