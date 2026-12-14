# geom.R - DESC
# /geom.R

# Copyright European Union, 2018
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

utils::globalVariables("iter")

# geom_flquantiles {{{

#' Sampling quantiles
#'
#' This `geom` calculates sampling quantiles and draws a ribbon for the quantile
#' range plus a line for the median (50\% quantile).
#'
#' As this `geom` outputs two layers, although based on different `geoms`,
#' interactions between common parameters need to be considered. The `fill` parameter
#' will only affect the quantile range `ribbon`, but `colour` will be passed to
#' both the `ribbon` and median `line` layers. The defaults are no lines on the quantiles
#' and "black" for the median line. The `alpha` value has been hard coded to 1
#' for the median line, so only affects the quantile `ribbon`. To change this,
#' call `stat_flquantiles` directly, as in the examples below.
#'
#' @name geom_flquantiles
#' @section Aesthetics:
#' `geom_flquantiles` understands the following aesthetics (required aesthetics are in bold):
#' - `*x*`
#' - `*y*`
#' - `alpha`
#' - `colour`
#' - `fill`
#' - `group`
#' - `linetype`
#' - `linewidth`
#' where some of them apply to the ribbons and some of them to the lines.
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_line
#' @inheritParams ggplot2::geom_ribbon
#' @param stat The statistical transformation to use on the data for this layer, as a string. Default is `stat_flquantiles`.
#' @param probs Quantiles to compute and draw, defaults to c(0.10, 0.90).
#' @param alpha Transparency for quantile ribbon.
#' @examples
#' data(ple4)
#' flq <- rnorm(250, catch(ple4), 200000)
#' ggplot(flq, aes(x=date, y=data)) +
#'   geom_flquantiles(probs=c(0.25, 0.50, 0.75), fill="red", alpha=0.25)
#' # Draw two quantiles with two calls to geom_flquantiles
#' ggplot(flq, aes(x=date, y=data)) +
#'   geom_flquantiles(probs=c(0.25, 0.50, 0.75), alpha=0.25, fill="red") +
#'   geom_flquantiles(probs=c(0.10, 0.90), alpha=0.15, fill="red")
#' # Use it on an FLQuants, colouring by their name
#' flqs <- FLQuants(A=rnorm(250, catch(ple4), 200000),
#'   B=rnorm(250, stock(ple4), 200000))
#' ggplot(flqs, aes(x=date, y=data, colour=qname)) +
#'   geom_flquantiles(probs=c(0.10, 0.50, 0.90), aes(fill=qname), alpha=c(0.30))
#' # Or facet them
#' ggplot(flqs, aes(x=date, y=data)) +
#'   geom_flquantiles(probs=c(0.10, 0.50, 0.90), fill="red", alpha=c(0.30)) +
#'   facet_grid(qname~.)

geom_flquantiles <- function(mapping = NULL, data = NULL, stat = statFLQuantiles(),
  position = "identity", show.legend = NA, inherit.aes = TRUE, na.rm = FALSE,
  probs=c(0.10, 0.50, 0.90), alpha=0.5, ...) {

  # Quantile ribbon, IF length(probs) > 1
  if(length(probs) > 1) {

  out <- list(

  layer(
    geom = GeomRibbon,
    mapping = mapping,
    data = data,
    stat = stat,
    position = position,
    show.legend = FALSE,
    inherit.aes = inherit.aes,
    params = list(probs=probs[c(1, length(probs))], alpha=alpha, 
      linewidth=0, ...)))
  } else {
    out <- list()
  }

  # ADD line?

  if((length(probs) %% 2) != 0) {

  out <- c(out, list(
       
  # Median line
  layer(
    geom = GeomLine,
    mapping = mapping,
    data = data,
    stat = stat,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    check.aes = FALSE,
    check.param = FALSE,
    params = list(probs=probs[ceiling(length(probs)/2)], ...)
  )))
  }

  return(out)
} # }}}

# stat_flquantiles {{{

statFLQuantiles <- function() ggproto("StatFLQuantiles", Stat, 
  required_aes = c("x", "y"),
  
  compute_group = function(data, scales, probs=c(0.10, 0.50, 0.90), na.rm=TRUE) {
    
    grid <- as.data.frame(do.call("rbind",
      as.list(tapply(data$y, data$x, quantile, na.rm=na.rm, names=FALSE,
      probs=probs))))
    
    grid$x <- as.numeric(rownames(grid))
    grid$PANEL <- unique(data$PANEL)
    grid$group <- unique(data$group)
    grid$colour <- unique(data$colour)
    grid$fill <- unique(data$fill)

    # TODO Output to vary with stat_flquantiles$geom, not probs
    if(length(probs) == 1) {
      grid$y <- grid[, 1]
    } else if(length(probs) == 2) {
      grid$ymin <- grid[, 1]
      grid$y <- NA
      grid$ymax <- grid[, 2]
    } else if(length(probs) == 3) {
      grid$ymin <- grid[, 1]
      grid$y <- grid[, 2]
      grid$ymax <- grid[, 3]
    } else { 
      stop("stat_flquantiles can only return a maximum of 3 quantiles")
    }
  grid
  }
)
 
#' @section Computed variables:
#' \describe{
#'   \item{y}{quantile, if only one requested or central one when if three}
#'   \item{ymin}{lower quantile, if two or three requested}
#'   \item{ymax}{upper quantile, if two or three requested}
#' }
#' @rdname geom_flquantiles
#' @details
#' `stat_flquantiles` will return between one and three `y` values depending on
#' the number of quantiles requested. If two quantiles are to be calculated, it
#' will return the corresponding `ymin` and `ymax`, to be used with, for example,
#' `geom_ribbon`. If only one quantile is to be calculated, it will be returned
#' as `y`, to be used typically by `geom_line`. Finally, if three values are passed
#' in the `probs` argument, all of the above will be returned, in the right order.
#' @examples
#' # For greater control, call stat_flquantiles directly with a geom
#' ggplot(flq, aes(x=year, y=data)) +
#'  stat_flquantiles(probs=c(0.10, 0.90), geom = "ribbon",
#'    fill="yellowgreen", alpha=0.30) +
#'  stat_flquantiles(probs=c(0.01), geom = "line",
#'    colour = "green4", linetype=3) +
#'  stat_flquantiles(probs=c(0.99), geom = "line",
#'    colour = "green4", linetype=3) +
#'  stat_flquantiles(probs=c(0.25, 0.75), geom = "ribbon",
#'    fill="green4", alpha=0.30) +
#'  stat_flquantiles(probs=c(0.50), geom = "line", linewidth=1.5,
#'    colour = "lightgreen") +
#'  stat_flquantiles(probs=c(0.50), geom = "line",
#'    colour = "darkgreen")
#' ggplot(flq, aes(x=year, y=data)) +
#'  stat_flquantiles(probs=c(0.50), geom = "line",
#'    colour = "darkgreen")
#' plot(flq, probs=0.50)


stat_flquantiles <- function(mapping = NULL, data = NULL, geom = "line",
  position = "identity", na.rm = TRUE, show.legend = NA, 
  inherit.aes = TRUE, ...) {

  layer(
    stat = statFLQuantiles(), data = data, mapping = mapping, geom = geom, 
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
} # }}}

# geom_flpar {{{

#' Horizontal lines for FLPar objects
#'
#' This `geom` shows a horizontal line for each `param` in a `FLPar` object and
#' labels it using the `param` dimnames, by calling `geom_hline` and
#' `ggrepel::geom_label_repel`. Separate labels and lines can be specified for
#' different facets by providing the `data` argument with an object of class
#' `FLPars` in which each element is named as the values of the facetting
#' variable.
#'
#' @name geom_flpar
#' @section Aesthetics:
#' `geom_flpar` understands the following aesthetics (required aesthetics are in bold). Some aesthetics apply to only one of the two elements, in parenthesis:
#' - `*x*`
#' - `y`, defaults to 90% of params value (text).
#' - `yintercept`, defaults to params value (line).
#' - `label`, defaults to params names.
#' - `alpha`
#' - `colour`
#' - `linetype` (line)
#' - `linewidth` (line)
#' - `fill` (label)
#' - `angle` (label)
#' - `family` (label)
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_hline
#' @inheritParams ggplot2::geom_label_repel
#' @param x Position for params labels on the x axis
#' @examples
#' data(ple4)
#' plot(ssb(ple4)) + geom_flpar(data=FLPar(Blim=300000), x=1960)
#' plot(ssb(ple4)) + geom_flpar(data=FLPar(Blim=300000), x=2015)
#' plot(ssb(ple4)) + geom_flpar(data=FLPar(Blim=300000, Bpa=230000), x=1960)
#' # geom works for multiple facets, separate params using name-matching FLPars()
#' plot(ple4, metrics=list(SSB=ssb, F=fbar)) +
#'   geom_flpar(data=FLPars(SSB=FLPar(Blim=300000, Bpa=230000),
#'   F=FLPar(FMSY=0.21)), x=c(1964))
#' # x and y positions can be altered by param
#' plot(ple4, metrics=list(SSB=ssb, F=fbar)) +
#'   geom_flpar(data=FLPars(SSB=FLPar(Blim=300000, Bpa=230000),
#'   F=FLPar(FMSY=0.21)), x=c(2015, 2015, 1960), y=c(340000, 180000, 0.18))

geom_flpar <- function(mapping = NULL, data, ..., x, na.rm=FALSE) {

  args <- list(...)

  if(is.null(mapping))
    mapping <- aes(x=x)
 
  # DATA
  data <- as(data, "data.frame")
  data$yintercept <- data$data
  data$y <- data$data 
  data$linetype <- letters[as.numeric(row.names(data)) + 1]
  data$label <- data$params

  # MAPPINGS from data: y, yintercept, label, linetype
  mapping$y <- aes(y=y)$y
  mapping$label <- aes(label=params)$label
  mapping$yintercept <- aes(yintercept=yintercept)$yintercept
  mapping$linetype <- aes(linetype=linetype)$linetype

  # ACCEPTED aesthetics by geom
  ahline <- c("alpha", "colour", "linetype", "linewidth", "yintercept")
  atext <- c("x", "y", "label", "alpha", "angle", "colour", "family",
    "fontface", "group", "hjust", "lineheight", "size", "vjust", "fill")
 
  list(

  # geom_hline
  layer(
    data = data,
    mapping = mapping[names(mapping) %in% ahline],
    stat = StatIdentity,
    geom = GeomHline,
    position = PositionIdentity,
    show.legend = FALSE,
    inherit.aes = FALSE,
    params = c(list(na.rm=na.rm), args[names(args) %in% ahline])
  ),

  # geom_label
  layer(
    data = do.call(cbind, c(list(data),
      args[!names(args) %in% c(ahline, atext)])),
    mapping = mapping[names(mapping) %in% atext],
    stat = StatIdentity,
    geom = GeomLabelRepel,
    position = PositionIdentity,
    show.legend = FALSE,
    inherit.aes = FALSE,
    params = c(list(na.rm=na.rm, label.size = NA ), args[names(args) %in% atext])
  )
  )
} # }}}

# geom_worms {{{

#' Add worms (individual iterations) to a ggplot
#'
#' Draws lines for individual iterations on top of an existing plot, typically
#' one showing probability intervals. If the plot or its layers define groups
#' through `colour`, `fill`, `group` or `linetype`, iterations are selected for
#' each group.
#'
#' @param iter Vector of iterations to plot. If `NULL`, the default, `n`
#'   iterations are chosen at random from those available.
#' @param n Number of random iterations per group. Ignored if `iter` is given.
#' @param ... Further arguments passed to [ggplot2::geom_line()].
#' @param object An object of class `flworms`, as returned by `geom_worms()`.
#' @param plot The ggplot object the worms are added to.
#'
#' @details
#' Iterations are shuffled once and each group takes the first `n` it contains,
#' so groups with the same iteration labels show the same iterations.
#'
#' Groups are read from the mappings present when `geom_worms()` is added, so
#' add it after any layer that defines them. Faceting does not define groups.
#' When groups exist, worms take the `colour` mapping or, failing that, the
#' `fill` mapping. Otherwise they are coloured by iteration.
#'
#' The random selection is made when the plot is first built, not when the layer
#' is added. Call [set.seed()] before building to make it reproducible. Each
#' new addition of `geom_worms()` to a plot makes its own selection.
#'
#' An error is raised, when the plot is built, if no data match `iter`. Values
#' of `iter` that are only partly present are silently skipped.
#'
#' @return `geom_worms()` returns an object of class `flworms`. Adding it to a
#'   ggplot returns that plot with an extra [ggplot2::geom_line()] layer.
#'
#' @examples
#' \dontrun{
#' data(ple4)
#' x <- rlnorm(200, log(catch(ple4)), 0.3)
#' set.seed(123)
#' plot(x) + geom_worms()
#' plot(x) + geom_worms(n = 3, linewidth = 0.3)
#' plot(x) + geom_worms(iter = 1:5, colour = "black")
#' }

geom_worms <- function(iter = NULL, n = 5, ...) {
  structure(list(iter = iter, n = n, args = list(...)), class = "flworms")
}

#' @rdname geom_worms
ggplot_add.flworms <- function(object, plot, ...) {

  # GET plot mappings
  maps <- c(list(plot$mapping), lapply(plot$layers, function(l) l$mapping))

  quos <- unlist(lapply(maps, function(m) {
    m <- as.list(m)
    m[names(m) %in% c("colour", "fill", "group", "linetype")]
  }), recursive = FALSE)

  # EXTRACT groups definitions
  vars <- unlist(lapply(quos, function(q) all.vars(rlang::quo_get_expr(q))))
  vars <- setdiff(intersect(unique(vars), names(plot$data)), "iter")

  # ADD if needed
  if (length(vars) == 0) {
    mapping <- aes(colour = iter, group = iter)
  } else {
    mapping <- aes(group = interaction(iter, !!!rlang::syms(vars)))

    # TAKE group colour (or fill)
    col <- c(quos[names(quos) == "colour"], quos[names(quos) == "fill"])

    if (length(col))
      mapping$colour <- col[[1]]
  }

  ord <- NULL

  # SELECT iters
  pick <- function(d) {

    d <- as.data.frame(d)
    
    if (is.null(ord)) {
      a <- as.character(if (is.null(object$iter)) unique(d$iter) else object$iter)
      ord <<- if (is.null(object$iter)) a[sample.int(length(a))] else a
    }

    grp <- if (length(vars)) interaction(d[vars], drop = TRUE) else rep(1, nrow(d))
    keep <- logical(nrow(d))
    
    for (i in split(seq_len(nrow(d)), grp)) {

      use <- ord[ord %in% d$iter[i]]

      if (is.null(object$iter))
        use <- head(use, object$n)
      
      keep[i] <- d$iter[i] %in% use
    }
    
    # STOP if iters not present
    if (!any(keep))
      stop("none of the requested iters are in the plot data")

    d[keep, ]
  }

  # ADD geom_line layer
  plot + do.call(geom_line, c(list(mapping = mapping, data = pick), object$args))
}

# }}}

# geom_fwd

# geom_vline(FLArray/FLQuant/FLPar)

# geom_hline(FLArray/FLQuant/FLPar)
