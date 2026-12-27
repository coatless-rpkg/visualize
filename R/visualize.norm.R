#' Visualize Normal Distribution
#'
#' Draws the normal distribution. A region is highlighted and its probability
#' reported.
#'
#' @param mu Mean of the distribution.
#' @param sd Standard deviation of the distribution. Must be greater than 0.
#' @inheritParams visualize.it
#' @inherit visualize.it return
#' @author James Balamuta
#' @export
#' @seealso [visualize.it()], [dnorm()].
#' @keywords continuous-distribution
#' @examples
#' # Evaluates lower tail.
#' visualize.norm(stat = 1, mu = 4, sd = 5, section = "lower")
#'
#' # Evaluates bounded region.
#' visualize.norm(stat = c(3, 6), mu = 5, sd = 3, section = "bounded")
#'
#' # Evaluates upper tail.
#' visualize.norm(stat = 1, mu = 3, sd = 2, section = "upper")
#'
#' # Highlights both tails.
#' visualize.norm(stat = c(-1.96, 1.96), section = "tails")
visualize.norm <- function(stat = 1, mu = 0, sd = 1, section = "lower",
                           fill = NULL, outline = NULL, engine = NULL) {
  visualize.it("norm", stat, list(mu = mu, sd = sd), section,
               fill = fill, outline = outline, engine = engine)
}
