# Sends a description to a drawing engine, or returns it undrawn. Base plots
# return their description invisibly, and ggplot2 returns the plot itself.
render <- function(x, engine, base, ggplot2) {
  engine <- pick(engine, "engine", "base")
  need(is.character(engine) && length(engine) == 1 && engine %in% c("base", "ggplot2", "none"),
       "`engine` must be one of \"base\", \"ggplot2\" or \"none\".")
  # An error in the request must not open a graph.
  force(x)
  if (engine == "none") return(x)
  if (engine == "ggplot2") return(ggplot2(x))
  base(x)
  invisible(x)
}

#' Work With the Result of a Plot
#'
#' Every function that draws a distribution also returns its numbers. With base
#' graphics the result comes back invisibly, so save it to use it. With
#' `engine = "none"` nothing is drawn and the result is all you get.
#'
#' @param x A result from [visualize.norm()], [visualize.compare()] or any
#'   other function in this package.
#' @param engine How to draw: `"base"` or `"ggplot2"`. See [visualize.it()].
#' @param ... Not used.
#'
#' @return `print()` and `plot()` return `x` invisibly, except that
#'   `plot(x, engine = "ggplot2")` returns a ggplot.
#'
#'   A result for one distribution is a list with the elements `distribution`,
#'   `type`, `params`, `stat`, `section`, `strict`, `probability`, `mean`,
#'   `variance` and `data`. The last one is a data frame with the values that
#'   were drawn: `x`, `y` and whether each lies in the `region`.
#' @seealso [visualize.it()]
#' @examples
#' result <- visualize.norm(1.96, engine = "none")
#' result
#' result$probability
#'
#' # Draw it later.
#' plot(result)
#' @name visualize-result
NULL

#' @rdname visualize-result
#' @export
print.visualize <- function(x, ...) {
  labels <- x$plot$labels
  cat(labels$title$text, labels$statement$text, labels$moments$text, sep = "\n")
  invisible(x)
}

#' @rdname visualize-result
#' @export
plot.visualize <- function(x, engine = NULL, ...) {
  render(x, plot_engine(engine), draw_base, draw_ggplot2)
}

# plot() always draws, also when the option asks for undrawn results.
plot_engine <- function(engine) {
  engine <- pick(engine, "engine", "base")
  if (identical(engine, "none")) "base" else engine
}
