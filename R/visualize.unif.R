#' Visualize Uniform Distribution
#'
#' Draws the uniform distribution, in which every value between two points is
#' equally likely. A region is highlighted and its probability reported.
#'
#' @param a Smallest possible value.
#' @param b Largest possible value. Must be greater than `a`.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dunif()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.unif(stat = 8.75, a = 7, b = 10, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.unif(stat = c(3, 6), a = 1, b = 7, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.unif(stat = 2, a = 1, b = 5, section = "upper")
visualize.unif <- function(stat = 1, a = 0, b = 1, section = "lower",
                           fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("unif", stat, list(a = a, b = b), section,
               fill = fill, outline = outline, engine = engine)
}
