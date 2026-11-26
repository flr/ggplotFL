# ggplotFL-package.R - Package documentation
# ggplotFL/R/ggplotFL-package.R

#' ggplotFL: Using ggplot2 in FLR
#'
#' Overloaded \code{ggplot} methods for FLR classes, ggplot-based versions of
#' the standard FLCore plots, and new geoms for FLR objects.
#'
#' @section Options:
#' Plot appearance can be changed for a whole session with R options, set
#' before the plots are built:
#'
#' \describe{
#'   \item{\code{ggplotFL.labels}}{A label function passed to
#'     \code{labels} in the axis scales of the plot methods. Defaults to
#'     \code{\link[scales]{label_comma}()}, giving values such as
#'     \code{1,500,000}. Use, for example,
#'     \code{options(ggplotFL.labels = scales::label_scientific())} to show
#'     values in scientific notation.}
#'   \item{\code{ggplotFL.strips}}{Position of the row strips of
#'     \code{facet_grid} plots. The default \code{"right"} keeps the strips
#'     on the right. Set \code{options(ggplotFL.strips = "left")} to move
#'     them to the left, as \code{\link{left_strips}()} does. Only plots with
#'     row facets are moved.}
#' }
#'
#' @examples
#' data(ple4)
#'
#' # Default: comma-separated labels, strips on the right
#' plot(ple4)
#'
#' # Strips on the left
#' options(ggplotFL.strips = "left")
#' plot(ple4)
#' options(ggplotFL.strips = NULL)
#'
#' # Scientific notation for axis labels
#' options(ggplotFL.labels = scales::label_scientific())
#' plot(ple4)
#' options(ggplotFL.labels = NULL)
#'
#' @name ggplotFL
#' @aliases ggplotFL-package
#' @keywords internal
"_PACKAGE"
