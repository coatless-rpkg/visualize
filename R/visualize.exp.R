#' Visualize Exponential Distribution
#'
#' Draws the exponential distribution, which describes the waiting time until an
#' event. A region is highlighted and its probability reported.
#'
#' @param theta Rate of the distribution, called `rate` in [dexp()]. The mean is
#'   `1 / theta`. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dexp()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.exp(stat = .5, theta = 3, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.exp(stat = c(1, 2), theta = 3, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.exp(stat = .5, theta = 3, section = "upper")
visualize.exp <- function(stat = 1, theta = 1, section = "lower",
                          fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("exp", stat, list(theta = theta), section,
               fill = fill, outline = outline, engine = engine)
}
