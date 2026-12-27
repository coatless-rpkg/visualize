#' Visualize F Distribution
#'
#' Draws the F distribution. A region is highlighted and its probability
#' reported.
#'
#' @param df1 First degrees of freedom. Must be greater than 0.
#' @param df2 Second degrees of freedom. Must be greater than 0. Up to 2, the
#'   mean is infinite and the variance undefined. Above 2 and up to 4, the
#'   variance is infinite.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [df()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.f(stat = 1, df1 = 5, df2 = 4, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.f(stat = c(3, 5), df1 = 6, df2 = 3, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.f(stat = 1, df1 = 5, df2 = 4, section = "upper")
visualize.f <- function(stat = 1, df1 = 5, df2 = 4, section = "lower",
                        fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("f", stat, list(df1 = df1, df2 = df2), section,
               fill = fill, outline = outline, engine = engine)
}
