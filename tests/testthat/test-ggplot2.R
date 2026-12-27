skip_if_not_installed("ggplot2", "3.4.0")

gg <- function(x) plot(x, engine = "ggplot2")
layers <- function(p) ggplot2::ggplot_build(p)$data
# The layers that use a color, such as the fill of the shaded region.
with_colour <- function(p, name, colour) {
  Filter(function(d) name %in% names(d) && nrow(d) > 0 && all(d[[name]] %in% colour), layers(p))
}

# The marks below the axis, in numbers of the axis.
gg_number_line <- function(p) {
  place <- Filter(function(layer) inherits(layer$geom, "GeomCustomAnn"), p$layers)[[1]]$geom_params
  marks <- place$grob$children[[1]]$children
  value <- function(unit) place$xmin + as.numeric(grid::convertX(unit, "npc")) * (place$xmax - place$xmin)
  rows <- function(kind, row) do.call(rbind, lapply(unname(Filter(function(g) inherits(g, kind), marks)), row))
  segments <- rows("segments", function(g) {
    data.frame(from = value(g$x0), to = value(g$x1), colour = g$gp$col, tick = as.numeric(g$y0) == 0)
  })
  list(
    ticks = segments$from[segments$tick],
    lines = segments[!segments$tick, c("from", "to", "colour")],
    dots = rows("circle", function(g) data.frame(x = value(g$x), solid = !is.na(g$gp$fill), colour = g$gp$col)),
    arrows = rows("polygon", function(g) data.frame(tip = value(g$x)[1], tail = value(g$x)[2], colour = g$gp$fill))
  )
}

# The entries of the legend, from top to bottom.
gg_legend_of <- function(p) {
  plot <- on_strict_pdf(ggplot2::ggplotGrob(p))
  keys <- NULL
  text <- list()
  walk <- function(g) {
    if (inherits(g, "text")) {
      text <<- c(text, if (is.expression(g$label)) as.list(g$label) else list(g$label))
    } else if (inherits(g, "rect") && !is.na(g$gp$fill)) {
      keys <<- rbind(keys, data.frame(colour = solid(g$gp$fill), type = NA, square = TRUE))
    } else if (inherits(g, "segments") && g$gp$lty != 0) {
      keys <<- rbind(keys, data.frame(colour = solid(g$gp$col), type = g$gp$lty, square = FALSE))
    }
    lapply(if (inherits(g, "gtable")) g$grobs else g$children[g$childrenOrder], walk)
  }
  lapply(plot$grobs[startsWith(plot$layout$name, "guide-box")], walk)
  keys$label <- text
  keys
}

test_that("engine = \"ggplot2\" returns a ggplot, visibly", {
  out <- withVisible(visualize.norm(1.96, engine = "ggplot2"))
  expect_true(out$visible)
  expect_s3_class(out$value, "ggplot")
})

test_that("every distribution draws cleanly on CRAN's strict pdf device", {
  for (i in seq_along(cases)) {
    # Sections take turns, because printing 68 plots takes a while.
    section <- sections[(i - 1) %% 4 + 1]
    stat <- if (section %in% c("lower", "upper")) cases[[i]]$stat[1] else cases[[i]]$stat
    p <- gg(describe_plot(visualize.distributions[[names(cases)[i]]], stat, cases[[i]]$params, section))
    on_strict_pdf(expect_silent(print(p)))
  }
})

test_that("extreme requests draw cleanly too", {
  on_strict_pdf(for (x in list(
    visualize.norm(1000, engine = "none"),
    visualize.norm(1000, section = "upper", engine = "none"),
    visualize.unif(100, section = "upper", engine = "none"),
    visualize.pois(-1, engine = "none"),
    visualize.pois(c(3, 3), section = "bounded", strict = TRUE, engine = "none"),
    visualize.binom(500000, size = 1e6, engine = "none"),
    visualize.chisq(1, df = 1, engine = "none"),
    visualize.t(1, df = 1, engine = "none")
  )) expect_silent(print(gg(x))))
})

test_that("bars hold the computed probabilities", {
  p <- visualize.pois(c(4, 6), section = "bounded", strict = c(TRUE, FALSE), engine = "ggplot2")
  shaded <- with_colour(p, "fill", "#13294B")[[1]]
  expect_equal(as.numeric(shaded$x), 5:6)
  expect_equal(shaded$y, dpois(5:6, 3.5))
  expect_equal(unique(shaded$colour), "#FF5F05")
  others <- Filter(function(d) all(c("fill", "ymin") %in% names(d)) && !any(d$fill %in% "#13294B"), layers(p))[[1]]
  expect_equal(as.numeric(others$x), setdiff(0:11, 5:6))
})

test_that("curves hold the computed density and shade up to the statistics", {
  p <- visualize.norm(c(-1, 1), section = "tails", engine = "ggplot2")
  shaded <- with_colour(p, "fill", "#13294B")[[1]]
  expect_equal(max(shaded$x[shaded$x < 0]), -1)
  expect_equal(min(shaded$x[shaded$x > 0]), 1)
  expect_equal(shaded$y, dnorm(shaded$x))
  expect_length(unique(shaded$group), 2)
  expect_equal(ggplot2::ggplot_build(p)$plot$data$y, dnorm(ggplot2::ggplot_build(p)$plot$data$x))
})

test_that("every value has a bar of the same width", {
  widths <- function(p) {
    bars <- Filter(function(d) all(c("xmin", "xmax", "fill") %in% names(d)), layers(p))
    lapply(bars, function(d) unique(round(as.numeric(d$xmax - d$xmin), 9)))
  }
  expect_equal(widths(visualize.pois(4, engine = "ggplot2")), list(2 * bar_half, 2 * bar_half))
  expect_equal(widths(visualize.binom(480, 1000, .5, engine = "ggplot2")), list(1, 1))
})

test_that("a curve is drawn in full, and the region gets an outline", {
  curve <- visualize.norm(c(-1, 2), section = "bounded", engine = "ggplot2")
  expect_equal(with_colour(curve, "colour", "grey50")[[1]]$y, curve$data$y)
  outline <- with_colour(curve, "colour", "#FF5F05")[[1]]
  expect_equal(range(outline$x), c(-1, 2))
  # It ends on the axis at both statistics.
  expect_equal(outline$y[c(1, nrow(outline))], c(0, 0))

  # Many thin bars share one.
  bars <- visualize.binom(c(480, 500), 1000, .5, "bounded", engine = "ggplot2")
  outline <- with_colour(bars, "colour", "#FF5F05")[[1]]
  expect_equal(range(outline$x), c(479.5, 500.5))
  expect_equal(max(outline$y), dbinom(500, 1000, .5))
})

test_that("statistics stand out on the axis", {
  p <- visualize.pois(c(4, 6), section = "tails", engine = "ggplot2")
  axis <- p$scales$get_scales("x")
  bold <- grepl("bold", vapply(axis$labels, deparse1, ""))
  expect_equal(axis$breaks[bold], c(4, 6))
  expect_equal(on_strict_pdf(gg_number_line(p))$ticks, c(4, 6))
})

test_that("open dots mark < and solid dots mark <=, at their statistic", {
  dots <- function(...) on_strict_pdf(gg_number_line(visualize.pois(..., engine = "ggplot2")))$dots
  expect_equal(dots(c(4, 6), section = "bounded", strict = c(TRUE, FALSE)),
               data.frame(x = c(4, 6), solid = c(FALSE, TRUE), colour = "#FF5F05"))
  expect_equal(dots(c(4, 6), section = "tails", strict = c(FALSE, TRUE)),
               data.frame(x = c(4, 6), solid = c(TRUE, FALSE), colour = "#FF5F05"))
})

test_that("the number line covers the region, and arrows point away from it", {
  marks <- function(...) on_strict_pdf(gg_number_line(visualize.norm(..., engine = "ggplot2")))
  edge <- visualize.norm(engine = "none")$plot$window

  lower <- marks(1)
  expect_equal(lower$lines$to, 1)
  expect_lte(lower$lines$from, edge[1])
  expect_lt(lower$arrows$tip, lower$arrows$tail)
  upper <- marks(1, section = "upper")
  expect_equal(upper$lines$from, 1)
  expect_gte(upper$lines$to, edge[2])
  expect_gt(upper$arrows$tip, upper$arrows$tail)

  between <- marks(c(-1, 1), section = "bounded")
  expect_equal(c(between$lines$from, between$lines$to), c(-1, 1))
  expect_null(between$arrows)
  tails <- marks(c(-1, 1), section = "tails")
  expect_equal(c(tails$lines$to[1], tails$lines$from[2]), c(-1, 1))
  expect_equal(sign(tails$arrows$tip - tails$arrows$tail), c(-1, 1))
})

test_that("marks are drawn outside the panel, also after zooming", {
  p <- visualize.pois(4, engine = "ggplot2")
  for (q in list(p, p + ggplot2::coord_cartesian(xlim = c(0, 6)))) {
    on_strict_pdf({
      print(q)
      grid::seekViewport("visualize-marks")
      # NA stands for clip = "off". Clipped marks would be invisible.
      expect_identical(grid::current.viewport()$clip, NA)
    })
  }
})

test_that("title, statement and moments become labels, with alt text", {
  x <- visualize.pois(c(4, 6), section = "bounded", strict = c(TRUE, FALSE), engine = "none")
  p <- gg(x)
  expect_equal(p$labels$title, as.expression(x$plot$labels$title$math))
  expect_equal(p$labels$subtitle, as.expression(x$plot$labels$statement$math))
  expect_equal(p$labels$caption, as.expression(x$plot$labels$moments$math))
  expect_equal(ggplot2::get_alt_text(p),
               "Poisson distribution, lambda = 3.5. P(4 < X <= 6) = 0.209. mean = 3.5, variance = 3.5.")
})

test_that("the result can be extended like any ggplot", {
  expect_silent(
    p <- visualize.norm(1.96, engine = "ggplot2") +
      ggplot2::theme_bw(16) +
      ggplot2::labs(x = "Height") +
      ggplot2::coord_cartesian(xlim = c(-2, 3)) +
      ggplot2::geom_vline(xintercept = 0)
  )
  on_strict_pdf(expect_silent(print(p)))
  expect_equal(p$labels$x, "Height")
})

test_that("a theme chosen with theme_set() is respected", {
  old <- ggplot2::theme_set(ggplot2::theme_grey())
  on.exit(ggplot2::theme_set(old))
  expect_equal(house_theme(), ggplot2::theme_minimal())
  ggplot2::theme_set(ggplot2::theme_bw(16))
  expect_equal(house_theme(), ggplot2::theme_bw(16))
})

test_that("the option switches the engine, and the argument wins", {
  old <- options(visualize.engine = "ggplot2")
  on.exit(options(old))
  expect_s3_class(visualize.norm(1), "ggplot")
  expect_s3_class(visualize.norm(1, engine = "none"), "visualize")
})

test_that("without ggplot2 the error says what to install", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  expect_error(visualize.norm(1, engine = "ggplot2"), "install.packages(\"ggplot2\")", fixed = TRUE)
})

test_that("comparisons draw cleanly and hold the computed numbers", {
  p <- visualize.compare(distribution("binom", 20, 0.5), distribution("norm", 10, sqrt(5)), stat = 12, engine = "ggplot2")
  expect_s3_class(p, "ggplot")
  on_strict_pdf(expect_silent(print(p)))
  curve <- with_colour(p, "colour", "#FF5F05")[[1]]
  expect_equal(curve$y, dnorm(curve$x, 10, sqrt(5)))
  bars <- Filter(function(d) all(c("fill", "ymin", "xmin") %in% names(d)) && all(d$fill == "#1D58A7"), layers(p))[[1]]
  # Room for the marks is only kept when there are some.
  labels <- function(p) as.character(p$scales$get_scales("x")$labels)
  expect_true(all(grepl("phantom", labels(p))))
  expect_false(any(grepl("phantom", labels(visualize.compare(distribution("t", 1), distribution("t", 2), engine = "ggplot2")))))
  expect_equal(sort(bars$y), sort(dbinom(as.numeric(bars$x), 20, 0.5)))
  expect_match(ggplot2::get_alt_text(p), "Binomial and Normal distributions. P(X <= 12). Binomial, size = 20, prob = 0.5: P = 0.868.", fixed = TRUE)
  on_strict_pdf(for (q in list(
    visualize.compare(distribution("t", 1), distribution("t", 5), distribution("norm"), stat = c(-2, 2), section = "tails", engine = "ggplot2"),
    visualize.compare(distribution("pois", 3), distribution("binom", 10, 0.3), engine = "ggplot2"),
    visualize.compare(distribution("binom", 200, 0.4), distribution("binom", 200, 0.5), stat = 90, engine = "ggplot2")
  )) expect_silent(print(q)))
})

test_that("the legend says which distribution is which", {
  p <- visualize.compare(
    distribution("binom", 20, 0.5), distribution("norm", 10, 2), distribution("norm", 12, 3),
    stat = 12, colors = c("#000080", "#FF6347", "#006400"), engine = "ggplot2"
  )
  legend <- gg_legend_of(p)
  labels <- visualize.compare(distribution("binom", 20, 0.5), distribution("norm", 10, 2), distribution("norm", 12, 3),
                              stat = 12, engine = "none")$plot$labels$legend
  expect_equal(legend$label, lapply(labels, `[[`, "math"))
  expect_equal(legend$colour, c("#000080", "#FF6347", "#006400"))
  # A square stands for bars, and a line of the same type for each curve.
  expect_equal(legend$square, c(TRUE, FALSE, FALSE))
  expect_equal(legend$type, c(NA, 2, 3))

  curves <- Filter(function(d) "linetype" %in% names(d) && all(d$linetype %in% 2:3), layers(p))[[1]]
  first <- curves[curves$colour == "#FF6347", ]
  second <- curves[curves$colour == "#006400", ]
  expect_equal(c(unique(first$linetype), unique(second$linetype)), c(2, 3))
  expect_equal(first$y, dnorm(first$x, 10, 2))
  expect_equal(second$y, dnorm(second$x, 12, 3))
})

test_that("a comparison shades the region of each distribution", {
  p <- visualize.compare(distribution("binom", 20, 0.5), distribution("norm", 10, sqrt(5)), stat = 12, engine = "ggplot2")
  filled <- Filter(function(d) "fill" %in% names(d), layers(p))
  bars <- Filter(function(d) "xmin" %in% names(d) && all(d$fill == "#1D58A7"), filled)[[1]]
  inside <- as.numeric(bars$x) <= 12
  expect_gt(min(bars$alpha[inside]), 2 * max(bars$alpha[!inside]))
  area <- Filter(function(d) all(d$fill == "#FF5F05"), filled)[[1]]
  expect_equal(max(area$x), 12)
  expect_true(all(area$alpha > 0.05 & area$alpha < 0.5))
  marks <- on_strict_pdf(gg_number_line(p))
  expect_equal(marks$dots[c("x", "solid")], data.frame(x = 12, solid = TRUE))
  expect_equal(marks$ticks, 12)
})
