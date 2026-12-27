#' Visualize Poisson Distribution
#'
#' Draws the Poisson distribution, which counts events that happen at a constant
#' rate. A region is highlighted and its probability reported.
#'
#' @param lambda Average number of events. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dpois()].
#' @keywords visualize
#' @examples
#' # Evaluates lower tail.
#' visualize.pois(stat = 1, lambda = 2, section = "lower", strict = FALSE)
#'
#' # Evaluates bounded region.
#' visualize.pois(stat = c(1, 3), lambda = 3, section = "bounded", strict = c(0, 1))
#'
#' # Evaluates upper tail.
#' visualize.pois(stat = 1, lambda = 2, section = "upper", strict = 1)
visualize.pois <- function(stat = 1, lambda = 3.5, section = "lower", strict = FALSE,
                           fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("pois", stat, list(lambda = lambda), section,
               strict = strict, fill = fill, outline = outline, engine = engine)
}
