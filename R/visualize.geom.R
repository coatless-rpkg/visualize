#' Visualize Geometric Distribution
#'
#' Draws the geometric distribution, which counts the failures before the first
#' success. A region is highlighted and its probability reported.
#'
#' @param prob Probability of success in each trial.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dgeom()].
#' @keywords visualize
#' @examples
#' # Evaluates lower tail.
#' visualize.geom(stat = 1, prob = 0.5, section = "lower", strict = FALSE)
#'
#' # Evaluates bounded region.
#' visualize.geom(stat = c(1, 3), prob = 0.35, section = "bounded", strict = c(0, 1))
#'
#' # Evaluates upper tail.
#' visualize.geom(stat = 1, prob = 0.5, section = "upper", strict = 1)
visualize.geom <- function(stat = 1, prob = .3, section = "lower", strict = FALSE,
                           fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("geom", stat, list(prob = prob), section,
               strict = strict, fill = fill, outline = outline, engine = engine)
}
