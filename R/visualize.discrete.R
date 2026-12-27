#' @rdname visualize.continuous
#' @export
visualize.discrete <- function(dist, stat = c(0, 1), params, section = "lower", strict = FALSE,
                               fill = NULL, outline = NULL, engine = NULL) {
  need(identical(dist$type, "discrete"), "`dist` is not discrete. Use visualize.continuous() instead.")
  render(describe_plot(dist, stat, params, section, strict, fill, outline), engine, draw_base, draw_ggplot2)
}
