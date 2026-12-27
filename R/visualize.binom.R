#' Visualize Binomial Distribution
#'
#' Draws the binomial distribution, which counts the successes in a fixed number
#' of trials. A region is highlighted and its probability reported.
#'
#' @param size Number of trials.
#' @param prob Probability of success in each trial.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dbinom()].
#' @keywords visualize
#' @examples
#' # Evaluates lower tail with equal to inequality.
#' visualize.binom(stat = 1, size = 3, prob = 0.5, section = "lower", strict = FALSE)
#'
#' # Evaluates bounded region with lower bound equal to and upper bound strict inequality.
#' visualize.binom(stat = c(1, 2), size = 5, prob = 0.35,
#'                 section = "bounded", strict = c(0, 1))
#'
#' # Evaluates upper tail with strict inequality.
#' visualize.binom(stat = 1, size = 3, prob = 0.5, section = "upper", strict = TRUE)
visualize.binom <- function(stat = 1, size = 3, prob = .5, section = "lower", strict = FALSE,
                            fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("binom", stat, list(size = size, prob = prob), section,
               strict = strict, fill = fill, outline = outline, engine = engine)
}
