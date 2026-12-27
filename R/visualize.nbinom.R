#' Visualize Negative Binomial Distribution
#'
#' Draws the negative binomial distribution, which counts the failures before a
#' given number of successes. A region is highlighted and its probability
#' reported.
#'
#' @param size Number of successes to wait for.
#' @param prob Probability of success in each trial.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dnbinom()].
#' @keywords visualize
#' @examples
#' # Evaluates lower tail.
#' visualize.nbinom(stat = 1, size = 5, prob = 0.5, section = "lower", strict = 0)
#'
#' # Evaluates bounded region.
#' visualize.nbinom(stat = c(1, 3), size = 10, prob = 0.35,
#'                  section = "bounded", strict = c(TRUE, FALSE))
#'
#' # Evaluates upper tail.
#' visualize.nbinom(stat = 1, size = 5, prob = 0.5, section = "upper", strict = 1)
visualize.nbinom <- function(stat = 1, size = 6, prob = .5, section = "lower", strict = FALSE,
                             fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("nbinom", stat, list(size = size, prob = prob), section,
               strict = strict, fill = fill, outline = outline, engine = engine)
}
