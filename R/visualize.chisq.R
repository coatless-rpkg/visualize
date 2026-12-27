#' Visualize Chi-squared Distribution
#'
#' Draws the chi-squared distribution. A region is highlighted and its
#' probability reported.
#'
#' @param df Degrees of freedom. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dchisq()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.chisq(stat = 1, df = 3, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.chisq(stat = c(1, 2), df = 6, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.chisq(stat = 1, df = 3, section = "upper")
visualize.chisq <- function(stat = 1, df = 3, section = "lower",
                            fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("chisq", stat, list(df = df), section,
               fill = fill, outline = outline, engine = engine)
}
