#' Visualize Gamma Distribution
#'
#' Draws the gamma distribution, which describes the waiting time until several
#' events. A region is highlighted and its probability reported.
#'
#' @param alpha Shape of the distribution, called `shape` in [dgamma()]. Must be
#'   greater than 0.
#' @param theta Rate of the distribution, called `rate` in [dgamma()]. The mean
#'   is `alpha / theta`. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dgamma()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluate lower tail.
#' visualize.gamma(stat = 1, alpha = 3, theta = 1, section = "lower")
#'
#' # Evaluate bounded section.
#' visualize.gamma(stat = c(0.75, 1), alpha = 3, theta = 1, section = "bounded")
#'
#' # Evaluate upper tail.
#' visualize.gamma(stat = 1, alpha = 3, theta = 1, section = "upper")
visualize.gamma <- function(stat = 1, alpha = 1, theta = 1, section = "lower",
                            fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("gamma", stat, list(alpha = alpha, theta = theta), section,
               fill = fill, outline = outline, engine = engine)
}
