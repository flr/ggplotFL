# annotate.R - DESC
# ~/Projects/FLR/code/ggplotFL/R/annotate.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


utils::globalVariables("x")

# annotation_flquantile_key {{{

#' Add an interval key to a quantile ribbon plot
#'
#' Draws a compact, one-line key inside a corner panel, showing a shaded
#' swatch for each ribbon interval and a line, labelled "Median" by default.
#'
#' @details
#' * Intervals are drawn with [geom_flquantiles()], each with a single
#'   constant `alpha`.
#' * The same interval does not appear with two different `alpha` values.
#'
#' Add the key **last**. The plot is built when the key is added, so later
#' changes to data, scales, facets or coordinates may misplace it.
#'
#' The key does not reserve space and can overlap data. Horizontally it is
#' aligned to the data range, vertically to the panel edge. It does not draw
#' the median line in the plot, and it takes no colours from the ribbons.
#'
#' @param position Corner for the key: `"bottomright"` (default),
#'   `"bottomleft"`, `"topright"` or `"topleft"`.
#' @param title Text shown before the swatches.
#' @param labels Labels for the intervals, ordered widest to narrowest, and line. If
#'   `NULL`, rounded percentage coverages are computed from `probs` and line set to 'Median'.
#' @param text_size Text size, in the units of [ggplot2::geom_text()] (mm).
#' @param key_colour Fill colour of the swatches, shaded using the ribbon
#'   alpha values.
#' @param text_colour Colour of the text and the median line symbol.
#' @param height Height of the key as a fraction of panel height.
#'
#' @return An object of class `flquantile_key`, to be added to a ggplot
#'   with `+`.
#'
#' @examples
#' data(ple4)
#' fqs <- rlnorm(250, log(catch(ple4)), 0.9)
#' plot(fqs, probs = c(0.1, 0.25, 0.5, 0.75, 0.9)) +
#'   annotation_flquantile_key(position = "topleft") 

annotation_flquantile_key <- function(position = "bottomright",
  title = "", labels = NULL, text_size = 3, key_colour = "auto",
  text_colour = "black", height = 0.065) {
    
  valid_positions <- c(
    "bottomright", "bottomleft",
    "topright", "topleft"
    )

  if (length(position) != 1L || !position %in% valid_positions) {
    stop("position must be one of: ",
      paste(valid_positions, collapse = ", "), call. = FALSE)
  }

  if (!is.numeric(text_size) ||
    length(text_size) != 1L ||
    !is.finite(text_size) ||
    text_size <= 0) {
      stop("`text_size` must be a single positive finite number.")
  }
  
  if (!is.numeric(height) ||
    length(height) != 1L ||
    !is.finite(height) ||
    height <= 0) {
      stop("`height` must be a single positive finite number.")
  }
  
  if (!is.null(labels) &&
    (!is.character(labels) ||
    anyNA(labels) ||
    any(!nzchar(trimws(labels))))) {
      stop("`labels` must be NULL or a character vector of non-empty labels.")
  }
  
  structure(
    list(
      position = position,
      title = title,
      labels = labels,
      text_size = text_size,
      key_colour = key_colour,
      text_colour = text_colour,
      height = height
    ),
    class = "flquantile_key"
)
}
# }}}

# .flquantile_get_intervals, flquantile_key_grob {{{

.flquantile_get_intervals <- function(p) {

  is_fan <- vapply(p$layers, function(l) {
    inherits(l$geom, "GeomRibbon") && inherits(l$stat, "StatFLQuantiles")
  }, logical(1))

  if (!any(is_fan)) {
    stop("No geom_flquantiles() ribbons found.", call. = FALSE)
  }

  rows <- lapply(p$layers[is_fan], function(l) {
    probs <- l$stat_params$probs
    alpha <- l$aes_params$alpha

    if (length(probs) < 2L || length(alpha) != 1L) {
      stop("Each ribbon needs `probs` and one constant `alpha`.",
           call. = FALSE)
    }

    if (!is.numeric(probs) ||
      any(!is.finite(probs)) ||
      any(probs < 0 | probs > 1)) {
        stop("Ribbon `probs` must contain at least two finite values in [0, 1].")
    }

    if (!is.numeric(alpha) ||
      length(alpha) != 1L ||
      !is.finite(alpha) ||
      alpha < 0 ||
      alpha > 1) {
        stop("Ribbon `alpha` must be a single finite number in [0, 1].")
    } 

    data.frame(lower = min(probs), upper = max(probs), alpha = alpha)
  })

  res <- unique(do.call(rbind, rows))

  if (anyDuplicated(res[c("lower", "upper")])) {
    stop("The same interval has different alpha values.", call. = FALSE)
  }

  res$coverage <- res$upper - res$lower
  res[order(res$coverage, decreasing = TRUE), ]
}


.flquantile_key_grob <- function(
  labels,
  line_label="Median",
  alpha,
  title = "Intervals:",
  position = "bottomright",
  text_size = 3,
  key_colour = "grey50",
  text_colour = "black",
  height = 0.065,
  x_anchor) {

  right <- position %in% c("bottomright", "topright")
  top <- position %in% c("topright", "topleft")

  # All dimensions below are relative to the panel.
  swatch_width <- grid::unit(5, "mm")
  swatch_height <- grid::unit(0.35, "npc")
  median_width <- grid::unit(5, "mm")
  title_spacing <- grid::unit(3, "mm")
  key_spacing <- grid::unit(3, "mm")

  grobs <- list()
  current_x <- grid::unit(0, "npc")

  title_grob <- grid::textGrob(
    title,
    x = current_x,
    y = grid::unit(0.5, "npc"),
    just = c("left", "centre"),
    gp = grid::gpar(
      fontsize = text_size * ggplot2::.pt,
      col = text_colour
    )
  )

  title_width <- grid::grobWidth(title_grob)
  grobs[[length(grobs) + 1L]] <- title_grob
  current_x <- current_x + title_width + title_spacing

  for (i in seq_along(labels)) {
    swatch_grob <- grid::rectGrob(
      x = current_x + swatch_width / 2,
      y = grid::unit(0.5, "npc"),
      width = swatch_width,
      height = swatch_height,
      gp = grid::gpar(
        fill = scales::alpha(key_colour, alpha[i]),
        col = NA
      )
    )

    grobs[[length(grobs) + 1L]] <- swatch_grob
    current_x <- current_x + swatch_width + key_spacing

    label_grob <- grid::textGrob(
      labels[i],
      x = current_x,
      y = grid::unit(0.5, "npc"),
      just = c("left", "centre"),
      gp = grid::gpar(
        fontsize = text_size * ggplot2::.pt,
        col = text_colour
      )
    )

    label_width <- grid::grobWidth(label_grob)
    grobs[[length(grobs) + 1L]] <- label_grob
    current_x <- current_x + label_width + key_spacing
  }

  median_grob <- grid::segmentsGrob(
    x0 = current_x,
    x1 = current_x + median_width,
    y0 = grid::unit(0.5, "npc"),
    y1 = grid::unit(0.5, "npc"),
    gp = grid::gpar(col = text_colour, lwd = 2)
  )

  grobs[[length(grobs) + 1L]] <- median_grob
  current_x <- current_x + median_width + key_spacing


  median_label <- grid::textGrob(
    line_label,
    x = current_x,
    y = grid::unit(0.5, "npc"),
    just = c("left", "centre"),
    gp = grid::gpar(
      fontsize = text_size * ggplot2::.pt,
      col = text_colour
    )
  )

  grobs[[length(grobs) + 1L]] <- median_label
  current_x <- current_x + grid::grobWidth(median_label)

  x_just <- if (right) "right" else "left"
  y_just <- if (top) "top" else "bottom"
  y_anchor <- if (top) 0.98 else 0.02

  grid::grobTree(
    children = do.call(grid::gList, grobs),
    vp = grid::viewport(
      x = grid::unit(x_anchor, "npc"),
      y = grid::unit(y_anchor, "npc"),
      width = current_x,
      height = grid::unit(height, "npc"),
      just = c(x_just, y_just),
      clip = "off"
    )
  )
}

# }}}

# GeomFLQuantileKey {{{

GeomFLQuantileKey <- ggplot2::ggproto(
  "GeomFLQuantileKey",
  ggplot2::Geom,

  required_aes = c("x", "y"),
  default_aes = ggplot2::aes(),

  draw_key = function(data, params, size) {
    grid::nullGrob()
  },

draw_panel = function(
    data,
    panel_params,
    coord,
    labels,
    line_label,
    alpha,
    title,
    position,
    text_size,
    key_colour,
    text_colour,
    height,
    x_extent
) {
  # x_extent comes from ggplot_build(), so it is already
  # in the scale-transformed coordinate system.
  endpoints <- coord$transform(
    data.frame(
      x = x_extent,
      y = rep(data$y[1], length(x_extent))
    ),
    panel_params
  )

  right <- position %in% c("bottomright", "topright")
  x_anchor <- if (right) max(endpoints$x) else min(endpoints$x)

  .flquantile_key_grob(
    labels = labels,
    line_label = line_label,
    alpha = alpha,
    title = title,
    position = position,
    text_size = text_size,
    key_colour = key_colour,
    text_colour = text_colour,
    height = height,
    x_anchor = x_anchor
  )
}

)
# }}}

# ggplot_add.flquantile_key {{{

ggplot_add.flquantile_key <- function(object, plot, object_name, ...) {
  
  intervals <- .flquantile_get_intervals(plot)
  n <- nrow(intervals)

  # Visible opacity of nested ribbons, widest first
  alpha <- 1 - cumprod(1 - intervals$alpha)
  coverage <- 100 * intervals$coverage

  labels <- object$labels
  line_label <- "Median"

  if (is.null(labels)) {
    labels <- paste0(round(coverage), "%")
  } else {
    if (!length(labels) %in% c(n, n + 1L)) {
      stop("`labels` must have one entry per interval, ",
        "optionally followed by a line label.", call. = FALSE)
    }
    
    if (length(labels) == n + 1L) {
      line_label <- labels[n + 1L]
      labels <- labels[seq_len(n)]
    }
  }

  # Build the existing plot to identify the corner panel and obtain
  # valid coordinates. The key is anchored inside the panel and does
  # not introduce new x/y scale limits.
  built <- ggplot2::ggplot_build(plot)
  layout <- built$layout$layout

  right <- object$position %in% c("bottomright", "topright")
  top <- object$position %in% c("topright", "topleft")

  target_row <- if (top) min(layout$ROW) else max(layout$ROW)
  target_col <- if (right) max(layout$COL) else min(layout$COL)

  target_layout <- layout[layout$ROW == target_row & layout$COL == target_col,
    ,drop = FALSE]

  if (nrow(target_layout) != 1L) {
    stop("Could not identify the target facet panel.", call. = FALSE)
  }

  target_panel <- target_layout$PANEL

  # Collect valid built coordinates from the selected panel.
  valid_data <- lapply(built$data, function(d) {
    if (!all(c("PANEL", "x", "y") %in% names(d))) {
      return(NULL)
    }

    keep <- as.character(d$PANEL) == as.character(target_panel) &
      is.finite(d$x) & is.finite(d$y)

    if (!any(keep)) {
      return(NULL)
    }

    d[keep, c("PANEL", "x", "y"), drop = FALSE]
  })

  is_fan <- vapply(plot$layers, function(l) {
    inherits(l$geom, "GeomRibbon") &&
      inherits(l$stat, "StatFLQuantiles")
  }, logical(1))
  

  key_colour <- object$key_colour
  
  if (identical(key_colour, "auto")) {
    fills <- unlist(lapply(built$data[is_fan], function(d) {
      if (!all(c("PANEL", "fill", "x", "ymin", "ymax") %in% names(d))) {
        return(character())
      }
  
      keep <- as.character(d$PANEL) == as.character(target_panel) &
        is.finite(d$x) &
        is.finite(d$ymin) &
        is.finite(d$ymax) &
        !is.na(d$fill)
  
      d$fill[keep]
    }), use.names = FALSE)
  
    if (length(fills) == 0L) {
      stop("Could not determine the ribbon fill colour.", call. = FALSE)
    }
  
    # Normalise equivalent names and hex colours before comparing them.
    rgba <- grDevices::col2rgb(fills, alpha = TRUE)
  
    if (any(rgba[4, ] != 255L)) {
      stop(
        "Automatic key colour does not support fills with embedded alpha. ",
        "Set `key_colour` explicitly.",
        call. = FALSE
      )
    }
  
    fills <- unique(grDevices::rgb(
      rgba[1, ], rgba[2, ], rgba[3, ],
      maxColorValue = 255
    ))
  
    key_colour <- if (length(fills) == 1L) {
      fills[1L]
    } else {
      "grey50"
    }
  }

  valid_data <- lapply(built$data[is_fan], function(d) {
    
    if (!all(c("PANEL", "x", "ymin", "ymax") %in% names(d))) {
      return(NULL)
    }
  
    keep <- as.character(d$PANEL) == as.character(target_panel) &
      is.finite(d$x) &
      is.finite(d$ymin) &
      is.finite(d$ymax)

    if (!any(keep)) {
      return(NULL)
    }

    out <- d[keep, c("PANEL", "x", "ymin"), drop = FALSE]
    names(out)[names(out) == "ymin"] <- "y"
  
    out
  })

  coords <- do.call(rbind, valid_data)
  
  # Keep the extent in transformed space for draw_panel().
  x_extent <- range(coords$x, finite = TRUE)
  
  # Return the layer's x and y values to data space before rebuilding.
  x_scale <- built$layout$panel_scales_x[[target_layout$SCALE_X[1L]]]
  y_scale <- built$layout$panel_scales_y[[target_layout$SCALE_Y[1L]]]
  
  key_x <- x_scale$get_transformation()$inverse(coords$x[1L])
  key_y <- y_scale$get_transformation()$inverse(coords$y[1L])
  

  # Include only the facet variables, not the panel-layout metadata.
  facet_vars <- setdiff(
    names(layout),
    c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y")
  )

  key_data <- data.frame(x = key_x, y = key_y)

  if (length(facet_vars) > 0L) {
    key_data <- cbind(
      key_data,
      target_layout[1, facet_vars, drop = FALSE]
    )
  }

  key_layer <- ggplot2::layer(
    data = key_data,
    mapping = ggplot2::aes(x = x, y = y),
    stat = "identity",
    geom = GeomFLQuantileKey,
    position = "identity",
    inherit.aes = FALSE,
    show.legend = FALSE,
    params = list(
      labels = labels,
      line_label = line_label,
      alpha = alpha,
      title = object$title,
      position = object$position,
      text_size = object$text_size,
      key_colour = key_colour,
      text_colour = object$text_colour,
      height = object$height,
      x_extent = x_extent
    )
  )

  plot$layers <- append(plot$layers, list(key_layer))

  plot
}

# }}}
