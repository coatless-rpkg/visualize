#' Visualize Hypergeometric Distribution
#'
#' Draws the hypergeometric distribution, which counts the white balls in a draw
#' without replacement. A region is highlighted and its probability reported.
#'
#' @param m Number of white balls.
#' @param n Number of black balls.
#' @param k Number of balls drawn, at most `m + n`.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dhyper()].
#' @keywords visualize
#' @examples
#' # Evaluates lower tail.
#' visualize.hyper(stat = 1, m = 4, n = 5, k = 3, section = "lower", strict = 0)
#'
#' # Evaluates bounded region.
#' visualize.hyper(stat = c(2, 4), m = 14, n = 5, k = 5,
#'                 section = "bounded", strict = c(0, 1))
#'
#' # Evaluates upper tail.
#' visualize.hyper(stat = 1, m = 4, n = 5, k = 3, section = "upper", strict = 1)
visualize.hyper <- function(stat = 1, m = 5, n = 4, k = 2, section = "lower", strict = FALSE,
                            fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("hyper", stat, list(m = m, n = n, k = k), section,
               strict = strict, fill = fill, outline = outline, engine = engine)
}
