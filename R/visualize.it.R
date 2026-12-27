#' Graph Any Supported Distribution
#'
#' Draws a distribution by its name in R, highlights a region and reports its
#' probability. The functions named after a distribution, such as
#' [visualize.norm()], do the same with named parameters.
#'
#' One default differs. For two statistics of a discrete distribution,
#' `strict = c(0, 1)` leaves out the upper one, as in earlier versions. The
#' functions named after a distribution include both.
#'
#' @param dist Name of the distribution in R, such as `"norm"` or `"binom"`.
#'   [visualize.distributions] lists all of them.
#' @param stat The statistic that marks the edge of the region. Bounded and
#'   two-tailed regions need two, as in `stat = c(-1.96, 1.96)`.
#' @param params A list with the parameters of the distribution, such as
#'   `list(mu = 0, sd = 1)`. Use the names of the arguments in the matching
#'   function or those that R uses, such as `mean` for `mu`, in any order.
#'   Values without a name are taken in the order of the matching function.
#' @param section Which region to highlight: `"lower"` for everything up to
#'   `stat`, `"upper"` for everything from `stat` on, `"bounded"` for the
#'   values between two statistics, or `"tails"` for the values outside them.
#' @param strict Whether to leave out the statistic itself. `FALSE` or `0`
#'   draws `<=` and `>=`, `TRUE` or `1` draws `<` and `>`.
#'   Give two values to treat each side of a bounded or two-tailed region on
#'   its own, as in `strict = c(TRUE, FALSE)`. Only discrete distributions use
#'   this, because a single value has no probability in a continuous one.
#' @param fill Color of the highlighted region.
#' @param outline Color of its outline and of the marks below the axis.
#' @param engine How to draw. `"base"` uses base graphics. `"ggplot2"` returns
#'   a ggplot that you can add to, and needs the ggplot2 package. `"none"`
#'   returns the numbers without drawing.
#'
#' @section Options:
#' `fill`, `outline` and `engine` can be set for a whole session or document,
#' as in `options(visualize.fill = "seagreen", visualize.engine = "ggplot2")`.
#' An argument in the call always wins.
#'
#' @return With base graphics, a result that holds the probability, the mean,
#'   the variance and the plotted data, returned invisibly. See
#'   [visualize-result]. With `engine = "ggplot2"`, a ggplot.
#' @author James Balamuta
#' @export
#' @seealso [visualize.compare()] to draw several distributions on one graph.
#'
#' Continuous distributions: [visualize.beta()], [visualize.cauchy()],
#' [visualize.chisq()], [visualize.exp()], [visualize.f()],
#' [visualize.gamma()], [visualize.lnorm()], [visualize.logis()],
#' [visualize.norm()], [visualize.t()], [visualize.unif()].
#'
#' Discrete distributions: [visualize.binom()], [visualize.geom()],
#' [visualize.hyper()], [visualize.nbinom()], [visualize.pois()],
#' [visualize.wilcox()].
#' @references <https://cran.r-project.org/view=Distributions>
#' @keywords visualize
#' @examples
#' # Defaults to the lower tail.
#' visualize.it(dist = "norm", stat = 1, list(mu = 3, sd = 2))
#'
#' # Highlight the upper tail.
#' visualize.it(dist = "norm", stat = 1, list(mu = 3, sd = 2), section = "upper")
#'
#' # Highlight what lies between two statistics.
#' visualize.it(dist = "norm", stat = c(-1, 1), list(mu = 0, sd = 1), section = "bounded")
#'
#' # Leave out the lower statistic, but not the upper one.
#' visualize.it(dist = "binom", stat = c(1, 3), params = list(size = 4, prob = .5),
#'              section = "bounded", strict = c(TRUE, FALSE))
#'
#' # Choose your own colors.
#' visualize.it(dist = "pois", stat = 2, params = list(lambda = 3.5),
#'              fill = "seagreen", outline = "black")
visualize.it <- function(dist = "norm", stat = c(0, 1), params = list(mu = 0, sd = 1),
                         section = if (length(stat) > 1) "bounded" else "lower", strict = c(0, 1),
                         fill = NULL, outline = NULL, engine = NULL) {
  entry <- find_distribution(dist)
  if (entry$type == "continuous") {
    visualize.continuous(entry, stat, params, section, fill, outline, engine)
  } else {
    visualize.discrete(entry, stat, params, section, strict, fill, outline, engine)
  }
}

find_distribution <- function(name) {
  known <- names(visualize.distributions)
  choices <- paste0("Choose one of: ", paste(sort(known), collapse = ", "), ".")
  need(is.character(name) && length(name) == 1,
       paste("Give the name of one distribution in quotes, such as \"norm\".", choices))
  need(tolower(name) %in% known, sprintf("\"%s\" is not a supported distribution. %s", name, choices))
  visualize.distributions[[tolower(name)]]
}
