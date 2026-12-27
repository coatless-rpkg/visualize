#' Explore Distributions in an App
#'
#' Opens an app in which you pick a distribution, change its parameters, move
#' the statistic and watch the probability change. A second tab compares
#' distributions. Both show the R code that draws the same graph.
#'
#' The app needs the shiny and bslib packages. It also runs in a web browser
#' without R, at <https://r-pkg.thecoatlessprofessor.com/visualize/demo/>.
#'
#' @param launch.browser Whether to open the app in your web browser. If
#'   `FALSE`, the address of the app is printed instead.
#' @param port Port to run the app on. `NULL` picks a free one.
#' @param host Address to run the app on. The default allows only your own
#'   computer to open it.
#'
#' @return An app that starts when it is printed, which happens on its own at
#'   the console. It can also be put on a Shiny server, with a file `app.R`
#'   that contains `visualize::visualize.app()`.
#' @seealso [visualize.it()] and [visualize.compare()], which draw the graphs.
#' @export
#' @examples
#' if (interactive()) {
#'   visualize.app()
#' }
visualize.app <- function(launch.browser = TRUE, port = NULL, host = "127.0.0.1") {
  need_packages(c("shiny", "bslib"), "`visualize.app()`")
  shiny::shinyAppDir(
    system.file("visualize-app", package = "visualize", mustWork = TRUE),
    options = list(launch.browser = launch.browser, port = port, host = host)
  )
}
