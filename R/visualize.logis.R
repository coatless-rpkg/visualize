#' Visualize Logistic Distribution
#'
#' Draws the logistic distribution. A region is highlighted and its probability
#' reported.
#'
#' @param location Location of the peak, which is also the mean.
#' @param scale Scale of the distribution. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dlogis()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.logis(stat = 1, location = 4, scale = 2, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.logis(stat = c(3, 5), location = 4, scale = 2, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.logis(stat = 1, location = 4, scale = 2, section = "upper")
visualize.logis <- function(stat = 1, location = 3, scale = 1, section = "lower",
                            fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("logis", stat, list(location = location, scale = scale), section,
               fill = fill, outline = outline, engine = engine)
}
