#' @section Learn more:
#' - `vignette("visualize")` explains how to read a graph and ask for a region.
#' - `vignette("strict-bounds")` shows when `<` and `<=` differ.
#' - `vignette("choosing-a-distribution")` helps to find the right distribution.
#' - `vignette("comparing-distributions")` puts several of them on one graph.
#' - [visualize.app()] opens an app to explore them.
#'
#' @keywords internal
#' @examples
#' # Each distribution has its own function.
#' visualize.binom(stat = 2, size = 4, prob = .5, section = "lower", strict = TRUE)
#'
#' # Shade the region between two statistics.
#' visualize.norm(stat = c(-1, 1), mu = 0, sd = 1, section = "bounded")
#'
#' # visualize.it() does the same for a distribution given by its name in R.
#' visualize.it(dist = "norm", stat = c(-1, 1), list(mu = 0, sd = 1), section = "bounded")
"_PACKAGE"

# The following block is used by usethis to automatically manage
# roxygen namespace tags. Modify with care!
## usethis namespace: start
## usethis namespace: end
NULL
