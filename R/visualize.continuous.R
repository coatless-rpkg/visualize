#' Graph a Continuous or a Discrete Distribution
#'
#' These functions draw an entry of the distribution table. Use
#' [visualize.it()] or a function such as [visualize.norm()] unless you want to
#' draw a distribution that visualize does not ship with.
#'
#' @param dist An entry in the format described at [visualize.distributions].
#' @param params A list with the parameters of the distribution, in order.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @seealso [visualize.it()] to draw a distribution by its name.
#' @keywords continuous-distribution
#' @export
#' @examples
#' # A distribution that visualize does not ship with.
#' weibull <- list(
#'   type = "continuous",
#'   name = "Weibull distribution",
#'   variable = "X",
#'   varsymbols = c("k", "lambda"),
#'   params = 2,
#'   init = function(params, ...) {
#'     k <- params[[1]]
#'     lambda <- params[[2]]
#'     c(lambda * gamma(1 + 1 / k), lambda^2 * (gamma(1 + 2 / k) - gamma(1 + 1 / k)^2))
#'   },
#'   density = function(x, params, ...) dweibull(x, params[[1]], params[[2]], ...),
#'   probability = function(q, params, ...) pweibull(q, params[[1]], params[[2]], ...),
#'   quantile = function(p, params, ...) qweibull(p, params[[1]], params[[2]], ...)
#' )
#' visualize.continuous(weibull, stat = c(1, 2), params = list(2, 1.5), section = "bounded")
visualize.continuous <- function(dist, stat = c(0, 1), params, section = "lower",
                                 fill = NULL, outline = NULL, engine = NULL) {
  need(identical(dist$type, "continuous"), "`dist` is not continuous. Use visualize.discrete() instead.")
  x <- describe_plot(dist, stat, params, section, fill = fill, outline = outline)
  if (x$section == "tails" && is.function(dist$symmetric) && !dist$symmetric(x$params)) {
    message("The ", sub("^([A-Z])([a-z])", "\\L\\1\\E\\2", dist$name, perl = TRUE),
            " is not symmetric, so its two tails can have different sizes.")
  }
  render(x, engine, draw_base, draw_ggplot2)
}
