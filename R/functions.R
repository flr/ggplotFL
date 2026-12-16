# functions.R - DESC
# ggplotFL/R/functions.R

# Copyright 2012-2017 FLR Team. Distributed under the GPL 2
# Maintainer: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu

utils::globalVariables(c("qname", "time"))

# eqlabel {{{

#' Functions create labels for FLSR models
#'
#' These functions create labels from FLSR models and params to be used, for
#' example, on the legend of the ggplot-based plot method for FLSRs
#'
#' @rdname labels
#' @aliases eqlabel
#' @param model a list of model formulas
#' @param param a list of FLPar objects for the params slot
#' @examples
#'  data(nsher)
#'  srs <- FLSRs(sapply(c('ricker', 'bevholt'), function(x) {
#'    y <- nsher
#'    model(y) <- x
#'    return(fmle(y))
#'  }))
#'  eqlabel(model=lapply(srs, model),
#'    param=lapply(srs, params))

eqlabel <- function(model, param) {

  # CREATE model formula labels
  labs <- sapply(names(model),
    function(x) deparse(do.call(substitute, list(model[[x]],
    env=lapply(as(param[[x]], 'list'), format, digits=4)))))
  # DROP "
  labs <- lapply(labs, function(x) gsub('"', '', x))
  # CHANGE ~ to %~%
  labs <- lapply(labs, function(x) gsub('~', '%~%', x))
  # CHANGE * to %.%
  labs <- lapply(labs, function(x) gsub('\\*', '%.%', x))

  # PARSE to get expression
  labs <- lapply(labs, function(x) parse(text=x))

  return(labs)
} # }}}

# modlabel {{{

#' @aliases modlabel
#' @rdname labels
#' @examples
#'  modlabel(model=lapply(srs, model),
#'    param=lapply(srs, params))

modlabel <- function(model, param) {

  # GET model name
  modn <- lapply(model, SRModelName)
  # GET params
  parn <- lapply(param, function(x) dimnames(x)$params)
 
  # ASSEMBLE param string
  par <- lapply(param, function(x)
    paste0("(", paste(format(c(iterMedians(x)), digits=4, trim=TRUE),
      collapse=", "), ")"))
 
  labs <- sapply(names(model), function(x) paste0(modn[[x]], par[[x]]))

  # PARSE to get expression
  labs <- lapply(labs, function(x) parse(text=x))

  return(labs)
} # }}}

# fl_labels {{{

# Axis label formatter, set per session with options(ggplotFL.labels=...)
fl_labels <- function() {
  getOption("ggplotFL.labels", scales::label_comma())
}
# }}}

# label_flqs {{{

#' A ggplot2 labeller for FLQuants
#'
#' Plots of \code{\link[FLCore]{FLQuants}} objects use by default
#' \code{\link[ggplot2]{facet_grid}} to separate the different elements. This 
#' function generates facet labels that have both the element name and the units
#' of measurement of each, as stored in the 'units' slot of each
#' \code{\link[FLCore]{FLQuant}}.
#'
#' Certain *units* are dropped from the label, as being uninformative: "NA", "NC",
#' "m", "z", and "prop". This can be selected with the *drop* argument.
#'
#' @param x An object of class \code{FLQuants}
#' @param drop Character string to be dropped from the label shen found in the
#' *units* slot. Defaults to c("NA", "NC", "m", "z", "prop")
#'
#' @return A ggplot2 labeller function
#'
#' @rdname label_flqs
#' @aliases label_flqs
#'
#' @author Iago Mosqueira (EC JRC)
#' @seealso \link[ggplot2]{labeller}
#' @keywords dplot

label_flqs <- function(x, drop=c("NA", "NC", "m", "f", "z", "prop")) {
		
  # GET named vector of uoms
  units <- unlist(lapply(lapply(x, units), paste, collapse=" "))
    
  return(format_label_flqs(units, names(x), drop=drop))
} # }}}

# format_label_flqs {{{

format_label_flqs <- function(units, names, 
  drop=c("NA", "NC", "m", "f", "z", "prop")) {
    
  # DROP certain units
  units[units %in% drop] <- ""
    
  # DROP NAs and empty characters
  units <- gsub("NA", "", units)
  units[units == " "] <- character(1)
  units <- gsub(" ", "~", units)

  # DROP unparseable strings
  units <- unlist(lapply(units, function(x)
    ifelse(class(try(parse(text=x), silent=TRUE)) == "try-error",
    character(1), x)))

  # DROP more unparseable units (w/o any alnum & not in uomTable)
  units[!uomUnits(units) & !grepl("[[:alnum:]]", units)]  <- character(1)

  # FORMAT
  idx <- units != ""
  units[idx] <- paste0("~(", units[idx], ")")

  # COERCE to expression by joining names, in backticks, and units
  units <- Map(function(x, y) parse(text=paste0(x, y)),
    x=names, y=units)

  #return(as_labeller(units, label_parsed))
  return(as_labeller(unlist(lapply(units, as.character)), label_parsed))
} # }}}

# human_numbers {{{

#' A ggplot2 number formatter
#'
#' This function formats numbers for output in a 'human' way.
#'
#' @param x An object of class \code{numeric}
#' @param smbl A character or symbol to be added prior to the number, e.g. an euro sign.
#' @param signif Number of significant figures
#'
#' @return A formatted character vector
#'
#' @rdname human_numbers
#'
#' @author Iago Mosqueira (EC JRC)
#' @seealso \link[ggplot2]{labeller}
#' @keywords dplot

human_numbers <- function(x = NULL, smbl ="", signif = 1){

   # humanity
   humanity <- function(y){

    if (!is.na(y)){
        tn <- round(abs(y) / 1e12, signif)
       b <- round(abs(y) / 1e9, signif)
       m <- round(abs(y) / 1e6, signif)
       k <- round(abs(y) / 1e3, signif)

      if (y >= 0){
        y_is_positive <- ""
      } else {
        y_is_positive <- "-"
      }

      if ( k < 1 ) {
        paste0( y_is_positive, smbl, round(abs(y), signif ))
        } else if ( m < 1){
        paste0 (y_is_positive, smbl,  k , "k")
      } else if (b < 1){
        paste0 (y_is_positive, smbl, m ,"m")
      }else if(tn < 1){
          paste0 (y_is_positive, smbl, b ,"bn")
      } else {
        paste0 (y_is_positive, smbl,  comma(tn), "tn")
      }
    } else if (is.na(y) | is.null(y)){
        "-"
    }
  }
  sapply(x, humanity)
} # }}}

# integer_breaks {{{
# BOrrowed from https://gist.github.com/jhrcook/eb7b63cc57c683a6eb4986c4107a88ec

#' Shows integer values in a programmatic and scalable fashion. 
#'
#' This function provides sensible breaks for integers
#'
#' @param n Number of breaks
#' @param ... Arguments to be passed to *pretty*
#'
#' @return A function to be called
#'
#' @rdname integer_breaks
#'
#' @author Iago Mosqueira (WMR)
#' @seealso \link[ggplot2]{labeller} \link[base]{pretty}
#' @keywords dplot

integer_breaks <- function(n = 5, ...) {
  fxn <- function(x) {
    breaks <- floor(pretty(x, n, ...))
    names(breaks) <- attr(breaks, "labels")
    breaks
  }
  return(fxn)
} # }}}

# pubpng {{{


#' Output ggplot object to PNG files with good quality settings.
#'
#' @param file Output file path and name.
#' @param plot ggplot object or command.
#' @param width Width of plot, in pixels. Defaults to 1600.
#' @param height Height of plot, in pixels. Defaults to 1400.
#' @param res Resolution, in ppi. Deagults to 200.
#'
#' @return TRUE if succesful, while file is saved to disk.
#' @seealso grDevices::png

pubpng <- function(file, plot, width=1600, height=1400, res=200) {

  png(filename=file, type="cairo", width=width, height=height, res=res)
  print(plot)
  dev.off()
  
  invisible(TRUE)
} # }}}

# -.gg {{{
# from: https://stackoverflow.com/questions/20249653/insert-layer-underneath-existing-layers-in-ggplot2-object

`-.gg` <- function(plot, layer) {
    if (missing(layer)) {
        stop("Cannot use `-.gg()` with a single argument. Did you accidentally put - on a new line?")
    }
    if (!is.ggplot(plot)) {
        stop('Need a plot on the left side')
    }
    plot$layers = c(layer, plot$layers)
    plot
}
# }}}

# .formula functions {{{

.splitformula <- function(f) {

  rhs <- if(length(f) > 2) f[[3L]] else f[[2L]]
  lhs <- if(length(f) > 2) f[[2L]] else NULL

  return(list(rhs=rhs, lhs=lhs))
}


.evalFormula <- function(f, x, p) {

  # SPLIT formula
  f <- .splitformula(f)

  # EXTRACT elements and name
  elems <- all.vars(f$rhs)
  nam <- format(f$lhs)

  # COERCE params into list
  pl <- as(p, 'list')

  # COMPUTE on x
  ms <- lapply(setNames(nm=elems[!elems %in% names(pl)]), function(e)
  do.call(e, list(x)))

  res <- FLQuants(A=eval(f$rhs, c(ms, pl)))

  names(res) <- nam

  return(res)
}
# }}}

# fl_strips {{{

# Applies left_strips() when options(ggplotFL.strips="left") is set
fl_strips <- function(p) {
  if (identical(getOption("ggplotFL.strips", "right"), "left") &&
    inherits(p$facet, "FacetGrid") && length(p$facet$params$cols) == 0)
    left_strips(p)
  else
    p
}
# }}}

# left_strips {{{

#' Move facet strips to the left of a facet_grid plot
#'
#' Takes a ggplot built with `facet_grid()` (for example from `plot()` on an
#' FLR object) and redraws its row facets with the strips on the left,
#' outside the axis. The scales setting and labeller are copied from the
#' original plot.
#'
#' @param p A ggplot object using `facet_grid()`.
#'
#' @return A ggplot object with the strips moved to the left.
#'
#' @examples
#' data(ple4)
#' left_strips(plot(ple4))

left_strips <- function(p) {

  f <- p$facet
  
  # CHECK facet_grid used
  if (!inherits(f, "FacetGrid")) stop("setaxis() needs a facet_grid plot")

  # EXTRACT scales argument
  sc <- if (isTRUE(f$params$free$x) && isTRUE(f$params$free$y)) "free"
    else if (isTRUE(f$params$free$y)) "free_y"
    else if (isTRUE(f$params$free$x)) "free_x"
    else "fixed"

  # MODIFY facet_grid asnd theme to move strips to left
  p + facet_grid(rows=f$params$rows, scales=sc, switch="y",
      labeller=f$params$labeller) +
    theme(strip.placement="outside",
          strip.background=element_blank(),
          strip.text.y.left=element_text(angle=90, hjust=0.5),
          strip.text.y=element_text(angle=0, hjust=1))
}
# }}}
