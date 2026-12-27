#' Visualize Beta Distribution
#'
#' Draws the beta distribution, which describes proportions between 0 and 1. A
#' region is highlighted and its probability reported.
#'
#' @param alpha First shape parameter, called `shape1` in [dbeta()]. Must be
#'   greater than 0.
#' @param beta Second shape parameter, called `shape2` in [dbeta()]. Must be
#'   greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dbeta()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.beta(stat = .5, alpha = 2, beta = 3, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.beta(stat = c(.5, 1), alpha = 4, beta = 3, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.beta(stat = .5, alpha = 2, beta = 3, section = "upper")
visualize.beta <- function(stat = 1, alpha = 3, beta = 2, section = "lower",
                           fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("beta", stat, list(alpha = alpha, beta = beta), section,
               fill = fill, outline = outline, engine = engine)
}
