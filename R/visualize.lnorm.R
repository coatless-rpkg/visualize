#' Visualize Log Normal Distribution
#'
#' Draws the log-normal distribution. Its logarithm follows a normal
#' distribution. A region is highlighted and its probability reported.
#'
#' @param meanlog Mean of the logarithm.
#' @param sdlog Standard deviation of the logarithm. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dlnorm()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.lnorm(stat = 10, meanlog = 3, sdlog = 1, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.lnorm(stat = c(3, 5), meanlog = 1, sdlog = 0.5, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.lnorm(stat = 10, meanlog = 3, sdlog = 1, section = "upper")
visualize.lnorm <- function(stat = 1, meanlog = 3, sdlog = 1, section = "lower",
                            fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("lnorm", stat, list(meanlog = meanlog, sdlog = sdlog), section,
               fill = fill, outline = outline, engine = engine)
}
