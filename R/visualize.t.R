#' Visualize Student's t Distribution
#'
#' Draws Student's t distribution. A region is highlighted and its probability
#' reported.
#'
#' @param df Degrees of freedom. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dt()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.t(stat = 1, df = 4, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.t(stat = c(3, 5), df = 6, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.t(stat = 1, df = 4, section = "upper")
visualize.t <- function(stat = 1, df = 3, section = "lower",
                        fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("t", stat, list(df = df), section,
               fill = fill, outline = outline, engine = engine)
}
