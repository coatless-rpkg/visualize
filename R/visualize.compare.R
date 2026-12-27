#' Compare Distributions on One Graph
#'
#' Draws up to six distributions on the same axes. Continuous distributions are
#' drawn as curves and discrete ones as bars. Give a statistic to highlight the
#' same region in each of them and to compare its probabilities.
#'
#' @param ... The distributions, each made with [distribution()], as in
#'   `distribution("norm", mu = 0, sd = 1)`.
#' @param stat The statistic that marks the edge of the region, or two of them
#'   for bounded and two-tailed regions. Without one, no region is highlighted.
#' @param strict Whether to leave out the statistic itself. `FALSE` or `0`
#'   draws `<=` and `>=`, `TRUE` or `1` draws `<` and `>`.
#'   Give two values to treat the two statistics differently. This changes the
#'   probabilities of discrete distributions only.
#' @param colors One color for each distribution. The default colors can be told
#'   apart with the common forms of color blindness.
#' @inheritParams visualize.it
#'
#' @section Options:
#' `colors` and `engine` can be set for a whole session or document, as in
#' `options(visualize.colors = c("navy", "tomato"))`. When a graph needs more
#' colors than the option holds, the default ones follow. An argument in the
#' call always wins.
#'
#' @return With base graphics, a result that holds a table with the parameters,
#'   mean, variance and probability of each distribution as `summary`, returned
#'   invisibly. See [visualize-result]. With `engine = "ggplot2"`, a ggplot.
#' @author James Balamuta
#' @seealso [distribution()] to name the distributions, and [visualize.it()] to
#'   draw a single one.
#' @keywords visualize
#' @export
#' @examples
#' # How close is the normal distribution to a binomial one?
#' visualize.compare(
#'   distribution("binom", size = 20, prob = .5),
#'   distribution("norm", mu = 10, sd = sqrt(5)),
#'   stat = 12
#' )
#'
#' # Student's t distribution approaches the normal distribution.
#' visualize.compare(
#'   distribution("t", df = 1),
#'   distribution("t", df = 5),
#'   distribution("norm"),
#'   stat = 2, section = "upper"
#' )
#'
#' # The numbers are returned, too.
#' result <- visualize.compare(
#'   distribution("pois", lambda = 3),
#'   distribution("binom", size = 10, prob = .3),
#'   stat = 2, engine = "none"
#' )
#' result$summary
visualize.compare <- function(..., stat = NULL, section = if (length(stat) > 1) "bounded" else "lower",
                              strict = FALSE, colors = NULL, engine = NULL) {
  render(describe_comparison(list(...), stat, section, strict, colors), engine,
         draw_base_comparison, draw_ggplot2_comparison)
}

# Six colors that stay apart with common forms of color blindness, checked in
# this order. Line types tell curves apart when a page is printed in gray.
compare_colors <- c("#1D58A7", "#FF5F05", "#0090A8", "#BF8000", "#A0286A", "#3C8D2F")

describe_comparison <- function(distributions, stat, section, strict, colors) {
  need_distributions(distributions)
  count <- length(distributions)
  dists <- unname(lapply(distributions, function(one) find_distribution(one$dist)))
  params <- unname(lapply(distributions, `[[`, "params"))
  colors <- pick_colours(colors, count)

  asked <- !is.null(stat)
  if (asked) {
    request <- check_request(stat, section, strict)
    stat <- request$stat
    section <- request$section
    strict <- request$strict
  }

  # One axis that fits everything. Bars need whole numbers in its middle.
  ranges <- mapply(function(dist, params) axis_range(dist, params, stat), dists, params)
  window <- c(min(ranges[1, ]), max(ranges[2, ]))
  discrete <- vapply(dists, function(dist) dist$type == "discrete", NA)
  if (any(discrete)) window <- pad_window(c(floor(window[1]), ceiling(window[2])), "discrete")

  # Bars stop where their distribution does. One for each value on the axis
  # could be millions of them.
  curves <- Map(function(dist, params, i) {
    data <- plot_data(dist, params, if (dist$type == "discrete") ranges[, i] else window, stat, section, strict)
    list(type = dist$type, data = data, height = plot_height(data))
  }, dists, params, seq_len(count))

  # What the distributions have in common, in the shape of a distribution.
  supports <- mapply(support_of, dists, params)
  letters <- unique(unlist(Map(variable_of, dists, params)))
  shared <- list(
    type = if (all(discrete)) "discrete" else "continuous",
    support = function(params) c(min(supports[1, ]), max(supports[2, ])),
    variable = if (length(letters) == 1) letters else "X"
  )

  moments <- mapply(moments_of, dists, params)
  summary <- data.frame(
    distribution = vapply(dists, `[[`, "", "name"),
    parameters = vapply(Map(params_label, dists, params), `[[`, "", "text"),
    mean = moments[1, ],
    variance = moments[2, ]
  )
  if (asked) {
    summary$probability <- mapply(function(dist, params) region_probability(dist, params, stat, section, strict), dists, params)
  }

  structure(list(
    summary = summary,
    stat = stat,
    section = if (asked) section,
    strict = if (asked) strict,
    curves = curves,
    plot = list(
      window = window,
      height = max(vapply(curves, `[[`, 0, "height")),
      marks = if (asked) region_marks(shared, NULL, window, stat, section, strict) else data.frame(),
      labels = list(
        title = families_label(dists),
        region = if (asked) region_label(shared, NULL, stat, section, strict),
        legend = Map(function(dist, params) {
          value <- if (asked) probability_value(dist, params, stat, section, strict)
          legend_label(dist, params, value, name = length(unique(summary$distribution)) > 1)
        }, dists, params),
        x = list(math = symbol_math(tolower(shared$variable)), text = tolower(shared$variable)),
        y = if (all(discrete)) "Probability" else if (any(discrete)) "Probability or density" else "Probability density"
      ),
      colors = colors
    )
  ), class = "visualize_compare")
}

need_distributions <- function(x) {
  example <- "Write each one like `distribution(\"norm\", mu = 0, sd = 1)`."
  need(length(x) > 0, paste("Give the distributions to compare.", example))
  # This is also where a misspelled argument ends up.
  for (i in seq_along(x)) {
    label <- if (is.null(names(x)) || !nzchar(names(x)[i])) paste("Argument", i) else paste0("`", names(x)[i], "`")
    need(inherits(x[[i]], "visualize_distribution"), paste(label, "is not a distribution.", example))
  }
  need(length(x) <= length(compare_colors),
       sprintf("At most six distributions can be told apart on one graph. You supplied %d.", length(x)))
}

pick_colours <- function(value, count) {
  if (is.null(value)) {
    # The option may hold fewer colors than a graph needs. Our own ones follow,
    # those with the same place first.
    value <- getOption("visualize.colors")
    ours <- c(compare_colors[seq_along(compare_colors) > length(value)], compare_colors)
    value <- c(value, setdiff(ours, toupper(value)))
  }
  known <- tryCatch(is.matrix(grDevices::col2rgb(value)), error = function(e) FALSE)
  need(known, "`colors` must be colors, such as \"steelblue\" or \"#13294B\".")
  need(length(value) >= count,
       sprintf("`colors` needs one color per distribution. You supplied %d for %d.", length(value), count))
  unname(value[seq_len(count)])
}

# Labels ----------------------------------------------------------------------

family <- function(dist) sub(" distribution$", "", dist$name)

# "Student's t and Normal distributions"
families_label <- function(dists) {
  names <- unique(vapply(dists, family, ""))
  last <- length(names)
  text <- if (last == 1) {
    paste(names, "distribution")
  } else {
    paste(paste(names[-last], collapse = ", "), "and", names[last], "distributions")
  }
  list(math = bquote(bold(.(text))), text = text)
}

legend_label <- function(dist, params, value, name) {
  label <- params_label(dist, params)
  if (name) {
    label <- list(math = bquote(.(family(dist)) * ",  " * .(label$math)), text = paste0(family(dist), ", ", label$text))
  }
  if (is.null(value)) return(label)
  list(
    math = bquote(.(label$math) * ":  " * .(call(value$relation, "P", value$math))),
    text = paste0(label$text, ": P ", value$text)
  )
}

# Methods ---------------------------------------------------------------------

#' @rdname visualize-result
#' @export
print.visualize_compare <- function(x, ...) {
  cat(x$plot$labels$title$text, x$plot$labels$region$text, sep = "\n")
  cat("\n")
  print(x$summary, digits = 4)
  invisible(x)
}

#' @rdname visualize-result
#' @export
plot.visualize_compare <- function(x, engine = NULL, ...) {
  render(x, plot_engine(engine), draw_base_comparison, draw_ggplot2_comparison)
}
