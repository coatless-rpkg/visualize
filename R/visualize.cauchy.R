#' Visualize Cauchy Distribution
#'
#' Draws the Cauchy distribution, whose tails are so heavy that it has no mean
#' and no variance. A region is highlighted and its probability reported.
#'
#' @param location Location of the peak, which is also the median.
#' @param scale Half the width of the middle half of the distribution. Must be
#'   greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dcauchy()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.cauchy(stat = 1, location = 4, scale = 2, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.cauchy(stat = c(3, 5), location = 5, scale = 3, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.cauchy(stat = 1, location = 4, scale = 2, section = "upper")
visualize.cauchy <- function(stat = 1, location = 2, scale = 1, section = "lower",
                             fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("cauchy", stat, list(location = location, scale = scale), section,
               fill = fill, outline = outline, engine = engine)
}
