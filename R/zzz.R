# zzz.R - Package options and startup messages
# ggplotFL/R/zzz.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


.onLoad <- function(libname, pkgname) {
  op <- options()
  defaults <- list(ggplotFL.probs = c(0.05, 0.25, 0.50, 0.75, 0.95))
  toset <- !(names(defaults) %in% names(op))
  if (any(toset)) options(defaults[toset])
  invisible()
}
