call_visualize <- function(name, stat, section, ...) {
  if (section %in% c("lower", "upper")) stat <- stat[1]
  suppressMessages(do.call(
    getExportedValue("visualize", paste0("visualize.", name)),
    c(list(stat = stat), cases[[name]]$params, list(section = section, ...))
  ))
}

test_that("every distribution and section draws cleanly on CRAN's strict pdf device", {
  for (name in names(cases)) for (section in sections) {
    on_strict_pdf(expect_silent(x <- call_visualize(name, cases[[name]]$stat, section)))
    expect_s3_class(x, "visualize")
  }
})

test_that("extreme requests draw cleanly too", {
  on_strict_pdf({
    expect_silent(visualize.norm(1000))
    expect_silent(visualize.norm(-1000))
    expect_silent(visualize.norm(10, section = "upper"))
    expect_silent(visualize.unif(100, section = "upper"))
    expect_silent(visualize.pois(-1))
    expect_silent(visualize.binom(5, size = 10, prob = 0))
    expect_silent(visualize.binom(500000, size = 1e6))
    expect_silent(visualize.norm(c(-0.01, 0.01), section = "bounded"))
    expect_silent(visualize.pois(c(3, 3), section = "bounded", strict = TRUE))
    expect_silent(visualize.chisq(1, df = 1))
    expect_silent(visualize.t(1, df = 1))
    expect_silent(visualize.norm(45000, mu = 50000, sd = 15000))
  })
})

test_that("base plots return their numbers without printing them", {
  on_strict_pdf({
    out <- withVisible(visualize.norm(1.96))
    expect_false(out$visible)
    expect_equal(out$value$probability, pnorm(1.96))
  })
})

test_that("values on the axis are data values, so other base functions line up", {
  on_strict_pdf({
    x <- visualize.norm(1.96)
    usr <- graphics::par("usr")
    pad <- 0.04 * diff(x$plot$window)
    expect_equal(usr[1:2], x$plot$window + c(-pad, pad))
    expect_equal(usr[3], 0)
    visualize.pois(4)
    expect_equal(graphics::par("usr")[3], 0)
    expect_true(graphics::par("usr")[1] < 0 && graphics::par("usr")[1] > -1.5)
  })
})

test_that("the text of a graph stands where it belongs", {
  for (x in list(visualize.pois(c(4, 6), section = "bounded", strict = c(TRUE, FALSE), engine = "none"),
                 visualize.chisq(2, df = 5, engine = "none"))) {
    text <- graph_text(plot(x))
    labels <- x$plot$labels
    expect_equal(text$title, labels$title$math)
    expect_equal(text$above, labels$statement$math)
    expect_equal(text$letter, labels$x$math)
    expect_equal(text$below, labels$moments$math)
    expect_equal(text$side, labels$y)
  }
})

test_that("both axes carry numbers, and statistics stand out", {
  x <- visualize.pois(c(4, 6), section = "tails", outline = "red", engine = "none")
  labels <- axis_text(plot(x))
  expect_equal(as.numeric(labels$label), labels$at)
  expect_equal(labels$label[labels$bold], c("4", "6"))
  axes <- drawn(plot(x), "C_axis")
  # A thick tick in the color of the marks. Places 12 and 14 hold both.
  thick <- Filter(function(call) call[[12]] == 3, axes)
  expect_length(thick, 1)
  expect_equal(thick[[1]][c(3, 14)], list(c(4, 6), "red"))
  side <- Filter(function(call) call[[2]] == 2, axes)
  expect_length(side, 1)
  expect_true(side[[1]][[4]])
  expect_true(side[[1]][[3]][1] == 0 && length(side[[1]][[3]]) > 2 && max(side[[1]][[3]]) <= 1.04 * x$plot$height)
})

test_that("open dots mark < and solid dots mark <=, right below their statistic", {
  dots <- function(...) number_line(visualize.pois(..., outline = "red"))$dots
  expect_equal(dots(c(4, 6), section = "bounded", strict = c(TRUE, FALSE)),
               data.frame(x = c(4, 6), solid = c(FALSE, TRUE), colour = "red"))
  expect_equal(dots(c(4, 6), section = "tails", strict = c(FALSE, TRUE)),
               data.frame(x = c(4, 6), solid = c(TRUE, FALSE), colour = "red"))
  expect_equal(dots(2, section = "upper", strict = TRUE), data.frame(x = 2, solid = FALSE, colour = "red"))
})

test_that("the number line covers the region, and arrows point away from it", {
  marks <- function(...) number_line(visualize.norm(..., outline = "red"))
  edge <- visualize.norm(engine = "none")$plot$window

  lower <- marks(1)
  expect_equal(lower$lines$to, 1)
  expect_lte(lower$lines$from, edge[1])
  expect_true(lower$arrows$tip < lower$arrows$tail && lower$arrows$tail < edge[1] + 0.3)
  upper <- marks(1, section = "upper")
  expect_equal(upper$lines$from, 1)
  expect_gte(upper$lines$to, edge[2])
  expect_true(upper$arrows$tip > upper$arrows$tail && upper$arrows$tail > edge[2] - 0.3)

  between <- marks(c(-1, 1), section = "bounded")
  expect_equal(c(between$lines$from, between$lines$to), c(-1, 1))
  expect_null(between$arrows)
  tails <- marks(c(-1, 1), section = "tails")
  expect_equal(c(tails$lines$to[1], tails$lines$from[2]), c(-1, 1))
  expect_equal(sign(tails$arrows$tip - tails$arrows$tail), c(-1, 1))
  expect_equal(unique(c(tails$lines$colour, tails$arrows$colour)), "red")

  # The inside of an open dot stays empty.
  open <- number_line(visualize.pois(c(2, 5), section = "bounded", strict = TRUE))$lines
  expect_true(open$from > 2 && open$from < 2.3 && open$to < 5 && open$to > 4.7)
})

test_that("bars in the region are filled and outlined, and the others are pale", {
  x <- visualize.pois(c(4, 6), section = "bounded", strict = c(TRUE, FALSE), fill = "navy", outline = "red", engine = "none")
  bars <- bars_of(plot(x))
  expect_equal(bars[[1]]$left + bar_half, x$data$x)
  expect_equal(bars[[1]]$height, dpois(x$data$x, 3.5))
  expect_gt(min(grDevices::col2rgb(bars[[1]]$fill)), 200)
  expect_equal(bars[[2]]$left + bar_half, 5:6)
  expect_equal(bars[[2]]$height, dpois(5:6, 3.5))
  expect_equal(bars[[2]][c("fill", "outline")], list(fill = "navy", outline = "red"))

  # Many thin bars share one outline.
  outline <- lines_of(visualize.binom(c(480, 500), 1000, .5, "bounded", outline = "red"))
  expect_length(outline, 1)
  expect_equal(outline[[1]]$colour, "red")
  expect_equal(range(outline[[1]]$x), c(479.5, 500.5))
  expect_equal(max(outline[[1]]$y), dbinom(500, 1000, .5))
})

test_that("a curve is drawn in full, with its region filled and outlined", {
  x <- visualize.norm(c(-1, 2), section = "bounded", fill = "navy", outline = "red", engine = "none")
  lines <- lines_of(plot(x))
  expect_equal(lines[[1]]$x, x$data$x)
  expect_equal(lines[[1]]$y, dnorm(x$data$x))
  outline <- lines[[2]]
  expect_equal(outline$colour, "red")
  expect_equal(range(outline$x), c(-1, 2))
  # It ends on the axis at both statistics.
  expect_equal(outline$y[c(1, length(outline$y))], c(0, 0))
  areas <- areas_of(plot(x))
  expect_length(areas, 1)
  expect_equal(range(areas[[1]]$x), c(-1, 2))
  expect_equal(areas[[1]]$fill, "navy")

  tails <- areas_of(visualize.norm(c(-1, 1), section = "tails"))
  expect_equal(c(max(tails[[1]]$x), min(tails[[2]]$x)), c(-1, 1))
})

test_that("drawing leaves the graphics settings alone", {
  settings <- c("mar", "mfrow", "mgp", "xpd", "cex", "lwd", "lty", "col", "fg", "bg", "font", "las", "tck", "tcl")
  on_strict_pdf({
    graphics::par(mfrow = c(2, 2), xpd = TRUE, las = 1)
    before <- graphics::par(settings)
    visualize.norm(c(-1, 1), section = "tails")
    visualize.pois(4)
    expect_equal(graphics::par(settings), before)
  })
})

test_that("text follows the foreground color, so a dark background needs nothing else", {
  graph <- function(...) {
    graphics::par(...)
    visualize.norm(1)
  }
  comparison <- function(...) {
    graphics::par(...)
    visualize.compare(distribution("norm"), distribution("t"), stat = 1)
  }
  for (draw in list(graph, comparison)) {
    colours <- text_colours(draw(bg = "black", fg = "white"))
    expect_true(all(c("main", "lab", "axis", "line") %in% names(colours)))
    expect_setequal(colours, "white")
    expect_setequal(text_colours(draw()), "black")
  }
  # Colors that somebody chose for a part of the text stay.
  colours <- text_colours(graph(bg = "black", fg = "white", col.main = "gold", col.axis = "gray80"))
  expect_equal(unique(colours[names(colours) == "main"]), "gold")
  expect_equal(unique(colours[names(colours) == "axis"]), "gray80")
  expect_equal(unique(colours[names(colours) == "lab"]), "white")
})

test_that("text shrinks until it fits a small panel", {
  on_strict_pdf(width = 4, height = 4, {
    graphics::par(mfrow = c(2, 2))
    graphics::plot.new()
    label <- title_label(visualize.distributions$hyper, list(m = 14, n = 5, k = 4))$math
    room <- panel_width()
    cex <- fit_cex(label, 1.2)
    expect_lt(cex, 1.2)
    expect_lte(graphics::strwidth(as.expression(label), "inches", cex = cex), room)
    expect_equal(fit_cex("x", 1.2), 1.2)
  })
})

test_that("text also fits where its width grows in steps, as on bitmap devices", {
  skip_if_not(capabilities("png"))
  file <- tempfile(fileext = ".png")
  grDevices::png(file, 7, 7, units = "in", res = 110)
  on.exit({
    grDevices::dev.off()
    unlink(file)
  })
  graphics::par(mfrow = c(2, 2))
  graphics::plot.new()
  for (sd in c(500, 5000, 50000, 500000)) {
    label <- title_label(visualize.distributions$norm, list(mu = 120000, sd = sd))$math
    cex <- fit_cex(label, 1.2)
    expect_lte(graphics::strwidth(as.expression(label), "inches", cex = cex), panel_width())
    expect_gt(cex, 0.9)
  }
})

test_that("axis labels never touch each other", {
  width <- function(label) 0.12 * nchar(label)
  apart <- function(ticks, width) {
    ticks <- ticks[order(ticks$at), ]
    ticks <- ticks[ticks$label != "", ]
    gap <- diff(ticks$at) - (width(ticks$label)[-1] + width(ticks$label)[-nrow(ticks)]) / 2
    all(gap > 0)
  }
  ticks <- axis_ticks(c(-3.3, 3.3), 1.96, "continuous", width)
  expect_true(apart(ticks, width))
  expect_true("1.96" %in% ticks$label)
  expect_false("2" %in% ticks$label)
  expect_false(2 %in% ticks$at)
  for (stat in list(c(-0.1, 0.1), c(1.9, 2), c(-3.2, 3.2), 0, 1.959964)) {
    expect_true(apart(axis_ticks(c(-3.3, 3.3), stat, "continuous", width), width))
  }
  # Salaries: labels are wide, so fewer of them fit.
  wide <- function(label) 1300 * nchar(label)
  ticks <- axis_ticks(c(103000, 137000), 123456, "continuous", wide)
  expect_true(apart(ticks, wide))
  expect_gt(nrow(ticks), 2)
  for (high in c(5.5, 20.5, 60.5, 400.5)) {
    scaled <- function(label) width(label) * high / 8
    ticks <- axis_ticks(c(-0.5, high), c(4, 5), "discrete", scaled)
    expect_true(apart(ticks, scaled))
    expect_true(all(ticks$at == round(ticks$at)) || any(grepl("4, 5", ticks$label)))
  }
})

test_that("counts in the billions still get a few round ticks", {
  ticks <- axis_ticks(c(-0.5, 2e10 + 0.5), 5, "discrete", function(label) 4e8 * nchar(label))
  ticks <- ticks[!ticks$statistic, ]
  expect_true(nrow(ticks) >= 2 && nrow(ticks) <= 10)
  expect_equal(ticks$at %% 1e9, rep(0, nrow(ticks)))
  on_strict_pdf(expect_silent(visualize.compare(distribution("pois", 3), distribution("norm", 0, 1e18), stat = 5)))
})

test_that("ticks step evenly, also where a label makes way for the statistic", {
  ticks <- axis_ticks(c(-0.5, 24.5), 12, "discrete", function(label) 0.8 * nchar(label))
  expect_equal(ticks$at, c(0, 5, 10, 15, 20, 12))
  expect_equal(ticks$label, c("0", "5", "", "15", "20", "12"))
  ticks <- axis_ticks(c(-0.5, 12.5), 4, "discrete", function(label) 0.2 * nchar(label))
  expect_equal(sort(ticks$at), 0:12)
})

test_that("a statistic is written on the axis the way it was typed", {
  bold <- function(code) {
    labels <- axis_text(code)
    labels$label[labels$bold]
  }
  expect_equal(bold(visualize.norm(1012.5, 1000, 15)), "1012.5")
  expect_equal(bold(visualize.norm(c(1000.1, 1000.4), 1000, 1, "bounded")), "1000.1, 1000.4")
  expect_equal(bold(visualize.unif(2026.5, 2026, 2027)), "2026.5")
  expect_equal(bold(visualize.norm(qnorm(.975))), "1.96")
  # Ticks around a large number stay apart, too.
  ticks <- axis_text(visualize.unif(1000000.5, 1000000, 1000001))
  expect_equal(ticks$label[ticks$bold], "1000000.5")
  expect_equal(as.numeric(ticks$label), ticks$at)
  expect_gt(nrow(ticks), 4)
})

test_that("a result prints as text and can be drawn again", {
  x <- visualize.pois(c(4, 6), section = "bounded", strict = c(TRUE, FALSE), engine = "none")
  expect_output(print(x), "Poisson distribution, lambda = 3.5\nP(4 < X <= 6) = 0.209\nmean = 3.5, variance = 3.5", fixed = TRUE)
  on_strict_pdf(expect_silent(plot(x)))
  on_strict_pdf(expect_identical(plot(x), x))
})

test_that("engine = \"none\" computes without opening a graphics device", {
  before <- grDevices::dev.list()
  out <- withVisible(visualize.norm(1.96, engine = "none"))
  expect_true(out$visible)
  expect_equal(out$value$probability, pnorm(1.96))
  expect_identical(grDevices::dev.list(), before)
})

# Resizing --------------------------------------------------------------------

test_that("a graph that is resized looks like one drawn at that size", {
  graphs <- list(
    curve = function() visualize.norm(c(-1.96, 1.96), section = "tails"),
    bars = function() visualize.binom(c(20, 60), 100, .5, "bounded", strict = c(1, 0)),
    comparison = function() visualize.compare(distribution("hyper", m = 50, n = 40, k = 30), distribution("norm", mu = 17, sd = 2.2), stat = 12),
    panels = function() {
      old <- graphics::par(mfrow = c(1, 2))
      visualize.norm(1)
      visualize.pois(2)
      graphics::par(old)
    }
  )
  for (name in names(graphs)) {
    # What plot windows, RStudio, knitr and Shiny do when the size changes.
    grDevices::pdf(NULL, 9, 9)
    grDevices::dev.control("enable")
    graphs[[name]]()
    recorded <- grDevices::recordPlot()
    grDevices::dev.off()
    page <- pdf_page(graphs[[name]], 5, 4)
    expect_identical(pdf_page(function() grDevices::replayPlot(recorded), 5, 4), page, info = name)
    # An empty page would look like itself, too.
    expect_gt(length(page), length(pdf_page(graphics::plot.new, 5, 4)) + 100)
  }
})

test_that("a resized page keeps only its own graph", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grDevices::dev.control("enable")
  visualize.norm(1)
  first <- length(grDevices::recordPlot()[[1]])
  visualize.norm(1)
  expect_length(grDevices::recordPlot()[[1]], first)
})

test_that("a call that stops with an error leaves the graph alone", {
  pages <- function(code) length(drawn(expect_error(code), "C_plot_new"))
  expect_equal(pages(visualize.norm(sd = -1)), 0)
  expect_equal(pages(visualize.it("norm", stat = "a")), 0)
  expect_equal(pages(visualize.compare(distribution("norm", sd = -1))), 0)
  expect_equal(pages(visualize.compare(distribution("norm"), stat = "a")), 0)
  expect_equal(length(drawn(visualize.norm(), "C_plot_new")), 1)
})
