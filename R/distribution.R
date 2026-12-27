#' A Distribution to Compare
#'
#' Names a distribution and sets its parameters for [visualize.compare()].
#'
#' @param dist Name of the distribution in R, such as `"norm"` or `"binom"`.
#'   [visualize.distributions] lists all of them.
#' @param ... Its parameters, such as `mu = 100, sd = 15`. They work like the
#'   arguments of the function that draws this distribution, [visualize.norm()]
#'   in this case. What you leave out keeps its default, so
#'   `distribution("norm")` is the standard normal distribution.
#' @param x A distribution.
#'
#' @return A distribution for [visualize.compare()]. It is a list with the name
#'   as `dist` and the parameters as `params`.
#' @author James Balamuta
#' @seealso [visualize.compare()]
#' @export
#' @examples
#' distribution("norm", mu = 100, sd = 15)
#'
#' # Save a distribution to use it more than once.
#' coin <- distribution("binom", size = 20, prob = .5)
#' visualize.compare(coin, distribution("norm", mu = 10, sd = sqrt(5)), stat = 12)
#' visualize.compare(coin, distribution("binom", size = 20, prob = .7), stat = 12)
distribution <- function(dist, ...) {
  entry <- find_distribution(dist)
  given <- list(...)
  # R itself matches the parameters, as the arguments of a function.
  take <- function() mget(names(entry$defaults))
  formals(take) <- entry$defaults
  params <- tryCatch(do.call(take, given), error = function(e) {
    known <- paste0("`", names(entry$defaults), "`")
    stop(sprintf("%s has the parameter%s %s: %s.", entry$name, if (length(known) > 1) "s" else "",
                 paste(known, collapse = ", "), conditionMessage(e)), call. = FALSE)
  })
  structure(list(dist = tolower(dist), params = check_params(entry, params)), class = "visualize_distribution")
}

#' @rdname distribution
#' @export
print.visualize_distribution <- function(x, ...) {
  cat(title_label(find_distribution(x$dist), x$params)$text, "\n", sep = "")
  invisible(x)
}
