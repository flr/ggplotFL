# palette.R - DESC
# ggplotFL/R/palette.R

# Copyright European Union, 2019
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.


# flpalette {{{

#' High-contrast palette and line types for ggplotFL
#'
#' Colours, line types, scales and theme settings used by default in the plot
#' methods of the ggplotFL package.
#'
#' \code{flpalette} holds seven colours chosen for lines on a white background:
#' red, dark blue, green, wine, ochre, purple and violet. \code{flinetypes}
#' holds the line type matching each position. Some colours can be hard to tell
#' apart, particularly with colour vision deficiency, so combine colour with
#' line type, direct labels or facets when plotting many groups.
#'
#' \code{flpalette_colours} extracts colours from the palette, and
#' \code{flpalette_grads} creates a function that interpolates between colours.
#' \code{scale_colour_flr}, \code{scale_fill_flr} and \code{scale_linetype_flr}
#' add the palette to a single plot. \code{theme_flr_palettes} sets it as the
#' default through the theme, so users can replace any scale without a message.
#' A complete theme, such as \code{theme_bw()}, added afterwards removes these
#' settings.
#'
#' @param n A single number of colours, taken from the start of the palette, or
#'   a vector of two or more positions.
#' @param palette Colours to interpolate between, defaults to \code{flpalette}.
#' @param discrete Is the variable discrete? Defaults to TRUE.
#' @param reverse Should the colours be reversed? Defaults to FALSE. For
#'   discrete scales, only the colours in use are reversed.
#' @param gradient Colours, from low to high, for continuous variables.
#' @param ... Further arguments passed to the scale function, or to
#'   \code{colorRampPalette} by \code{flpalette_grads}.
#'
#' @return \code{flpalette_colours} returns a character vector of HEX codes,
#'   \code{flpalette_grads} a function of the number of colours, the
#'   \code{scale_*} functions a ggplot2 scale, and \code{theme_flr_palettes} a
#'   ggplot2 theme object.
#'
#' @name flpalette
#' @rdname flpalette
#' @author The FLR Team
#' @keywords color
#' @examples
#' flpalette
#' scales::show_col(flpalette)
#'
#' flpalette_colours()
#' flpalette_colours(5)
#' flpalette_colours(2:3)
#'
#' flpalette_grads(flpalette_colours(c(1, 3)))(20)
#'
#' p <- ggplot2::ggplot(mtcars,
#'     ggplot2::aes(wt, mpg, colour = factor(cyl), linetype = factor(cyl))) +
#'   ggplot2::geom_line()
#' p + scale_colour_flr() + scale_linetype_flr()
#' p + theme_flr_palettes()
NULL

# }}}

# flpalette & flinetypes {{{

#' @rdname flpalette
flpalette <- c("#B91D27", "#3F3FA0", "#2E8B57", "#882255", "#AA7700",
  "#AA4499", "#9966CC")

#' @rdname flpalette
flinetypes <- c("solid", "solid", "longdash", "dashed", "solid",
  "dotdash", "twodash")
# }}}

# flpalette_colours & grads {{{

#' @rdname flpalette
flpalette_colours <- function(n = length(flpalette)) {
  idx <- if (length(n) == 1) seq_len(n) else n
  if (any(idx > length(flpalette))) {
    stop("flpalette has only ", length(flpalette), " colours.")
  }
  unname(flpalette[idx])
}

#' @rdname flpalette
flpalette_grads <- function(palette = flpalette, reverse = FALSE, ...) {
  if (reverse)
    palette <- rev(palette)

  grDevices::colorRampPalette(palette, ...)
}
# }}}

# scale_colour_flr, scale_fill_flr, scale_linetype_flr {{{
#' @rdname flpalette
scale_colour_flr <- function(discrete = TRUE, reverse = FALSE, ...,
  gradient = c("#6699CC", "#332288")) {
  if (discrete) {
    pal <- function(n) {
      cols <- flpalette_colours(n)
      if (reverse) rev(cols) else cols
    }
    ggplot2::discrete_scale("colour", palette = pal, ...)
  } else {
    if (reverse) gradient <- rev(gradient)
    ggplot2::scale_colour_gradientn(colours = gradient, ...)
  }
}

#' @rdname flpalette
scale_fill_flr <- function(discrete = TRUE, reverse = FALSE, ...,
  gradient = c("#DEEBF7", "#332288")) {
  if (discrete) {
    pal <- function(n) {
      cols <- flpalette_colours(n)
      if (reverse) rev(cols) else cols
    }
    ggplot2::discrete_scale("fill", palette = pal, ...)
  } else {
    if (reverse) gradient <- rev(gradient)
    ggplot2::scale_fill_gradientn(colours = gradient, ...)
  }
}

#' @rdname flpalette
scale_linetype_flr <- function(...) {
  ggplot2::scale_linetype_manual(..., values = flinetypes)
}
# }}}

# theme_flr_palettes {{{

#' @rdname flpalette
theme_flr_palettes <- function() {
  ggplot2::theme(
    palette.colour.discrete = flpalette_colours,
    palette.fill.discrete = flpalette_colours,
    palette.linetype.discrete = function(n) flinetypes[seq_len(n)],
    palette.colour.continuous = c("#6699CC", "#332288"),
    palette.fill.continuous = c("#DEEBF7", "#332288")
  )
}
# }}}

# scale_colo(u)r_unit {{{

#' Colour scale for the unit dimension of FLR plots
#'
#' Colours lines by the levels of the \code{unit} dimension. Quantities
#' without units (level \code{"unique"}) are drawn in a single colour
#' and left out of the legend. Replaces any existing colour scale.
#'
#' @param values Named vector of colours, one for each unit. Defaults to
#'   \code{flpalette_colours()}.
#' @param other Colour for \code{"unique"} lines.
#' @param breaks Units to show in the legend. Defaults to all except
#'   \code{"unique"}. Does not remove any lines from the plot.
#' @param name Legend title. \code{NULL} for none.
#'
#' @return An object to be added to a \code{ggplot} with \code{+}. The plot
#'   data must have a \code{unit} column mapped to colour.
#'
#' @examples
#' data(ple4)
#' # Plot `ple4` with catches()
#' p <- plot(ple4, metrics = list(R = rec, SSB = ssb, C = catches, F = fbar))
#' # Add a colour scale for the unit dimension
#' p + scale_colour_unit() +
#'   ggplot2::theme(legend.position = "bottom")
#' p + scale_color_unit(other = "grey30") +
#'   ggplot2::theme(legend.position = "bottom")
#' # Applies on panels with mutiple units
#' data(ple4sex)
#' plot(ple4sex) + scale_colour_unit() +
#'   ggplot2::theme(legend.position = "bottom")

scale_colour_unit <- function(values = NULL, other = "black",
    breaks = NULL, name = NULL) {
  structure(list(values = values, other = other, breaks = breaks,
    name = name), class = "scale_colour_unit")
}

#' @rdname scale_colour_unit
scale_color_unit <- scale_colour_unit

ggplot_add.scale_colour_unit <- function(object, plot, ...) {
  u <- setdiff(unique(as.character(plot$data$unit)), "unique")
  values <- object$values
  if (is.null(values)) {
    values <- flpalette_colours(length(u))
    names(values) <- u
  }
  stopifnot(all(u %in% names(values)))
  breaks <- object$breaks
  if (is.null(breaks)) breaks <- u
  plot + scale_colour_manual(values = c(values, unique = object$other),
    breaks = breaks, name = object$name)
}
# }}}
