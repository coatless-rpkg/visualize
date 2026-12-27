#' Visualize Wilcoxon Rank Sum Distribution
#'
#' Draws the distribution of the Wilcoxon rank sum statistic for two samples
#' that do not differ. A region is highlighted and its probability reported.
#'
#' @param m Size of the first sample.
#' @param n Size of the second sample.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dwilcox()].
#' @keywords visualize
#' @examples
#' # Evaluates lower tail.
#' visualize.wilcox(stat = 5, m = 7, n = 3, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.wilcox(stat = c(6, 12), m = 5, n = 4, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.wilcox(stat = 5, m = 7, n = 3, section = "upper")
visualize.wilcox <- function(stat = 1, m = 7, n = 3, section = "lower", strict = FALSE,
                             fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("wilcox", stat, list(m = m, n = n), section,
               strict = strict, fill = fill, outline = outline, engine = engine)
}
