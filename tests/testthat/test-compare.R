compare <- function(..., engine = "none") visualize.compare(..., engine = engine)
approximation <- function(...) {
  compare(distribution("binom", 20, 0.5), distribution("norm", mu = 10, sd = sqrt(5)), ...)
}

test_that("distribution() takes parameters the way the function for that distribution does", {
  params <- function(...) distribution(...)$params
  expect_equal(params("norm", mu = 100, sd = 15), list(mu = 100, sd = 15))
  expect_equal(params("norm", sd = 2), list(mu = 0, sd = 2))
  expect_equal(params("norm", 10), list(mu = 10, sd = 1))
  expect_equal(params("norm", 10, mu = 2), list(mu = 2, sd = 10))
  # Parameters such as `n` are not taken for an argument of distribution().
  expect_equal(params("hyper", m = 50, n = 40, k = 30), list(m = 50, n = 40, k = 30))
  for (dist in names(visualize.distributions)) {
    drawn <- do.call(paste0("visualize.", dist), list(engine = "none"))
    expect_equal(params(dist), drawn$params, info = dist)
  }
})

test_that("distribution() names what is wrong", {
  expect_error(distribution("normal"), "\"normal\" is not a supported distribution")
  expect_error(distribution(norm), "in quotes, such as \"norm\"")
  expect_error(distribution(c("norm", "t")), "in quotes, such as \"norm\"")
  expect_error(distribution("norm", mean = 0),
               "Normal distribution has the parameters `mu`, `sd`: unused argument (mean = 0).", fixed = TRUE)
  expect_error(distribution("norm", 0, 1, 2), "has the parameters `mu`, `sd`: unused argument (2).", fixed = TRUE)
  expect_error(distribution("t", 1, 2), "Student's t distribution has the parameter `df`: unused", fixed = TRUE)
  expect_error(distribution("norm", sd = -1), "`sd` must be greater than 0", fixed = TRUE)
  expect_error(distribution("norm", mu = NULL), "`mu` must be a single finite number", fixed = TRUE)
  expect_error(distribution("norm", mu = not_there), "not_there")
})

test_that("a distribution prints its name and parameters", {
  expect_output(print(distribution("norm", mu = 100, sd = 15)), "^Normal distribution, mu = 100, sd = 15$")
  expect_output(expect_invisible(print(distribution("t"))))
})

test_that("each distribution keeps its own numbers (#6)", {
  x <- approximation(stat = 12)
  expect_s3_class(x, "visualize_compare")
  expect_equal(x$summary$distribution, c("Binomial distribution", "Normal distribution"))
  expect_equal(x$summary$parameters, c("size = 20, prob = 0.5", "mu = 10, sd = 2.236"))
  expect_equal(x$summary$mean, c(10, 10))
  expect_equal(x$summary$variance, c(5, 5))
  expect_equal(x$summary$probability, c(pbinom(12, 20, 0.5), pnorm(12, 10, sqrt(5))))
})

test_that("strict and section apply to every distribution", {
  x <- compare(distribution("pois", 3.5), distribution("binom", 7, 0.5), stat = c(2, 4), section = "tails", strict = c(TRUE, FALSE))
  expect_equal(x$summary$probability,
               c(ppois(1, 3.5) + 1 - ppois(3, 3.5), pbinom(1, 7, 0.5) + 1 - pbinom(3, 7, 0.5)))
  expect_equal(compare(distribution("norm"), stat = c(-1, 1))$section, "bounded")
})

test_that("a distribution can be used several times, and saved for later", {
  standard <- distribution("norm")
  x <- compare(distribution("t", df = 1), distribution("t", df = 5), standard, distribution("norm", sd = 2), stat = 2)
  expect_equal(x$summary$parameters, c("df = 1", "df = 5", "mu = 0, sd = 1", "mu = 0, sd = 2"))
  expect_equal(x$summary$probability, c(pt(2, 1), pt(2, 5), pnorm(2), pnorm(2, 0, 2)))
})

test_that("without a statistic there is no probability", {
  x <- approximation()
  expect_named(x$summary, c("distribution", "parameters", "mean", "variance"))
  expect_equal(nrow(x$plot$marks), 0)
  expect_false(any(vapply(x$curves, function(curve) any(curve$data$region), NA)))
})

test_that("all distributions share an axis that fits each of them", {
  x <- compare(distribution("norm", -10), distribution("norm", 10))
  expect_true(x$plot$window[1] < -12 && x$plot$window[2] > 12)
  for (curve in x$curves) expect_equal(range(curve$data$x), x$plot$window)
  x <- approximation()
  expect_equal(x$plot$window %% 1, c(0.5, 0.5))
  expect_equal(x$curves[[1]]$data$y, dbinom(x$curves[[1]]$data$x, 20, 0.5))
  expect_equal(x$curves[[2]]$data$y, dnorm(x$curves[[2]]$data$x, 10, sqrt(5)))
  expect_gte(x$plot$height, max(dbinom(0:20, 20, 0.5), dnorm(0, 0, sqrt(5))))
})

test_that("bars stop where their distribution does, so scales can differ a lot", {
  rows <- function(...) vapply(compare(...)$curves, function(curve) nrow(curve$data), 0L)
  expect_lt(max(rows(distribution("pois", 3), distribution("norm", 0, 1e6))), 1000)
  expect_lt(max(rows(distribution("pois", 3), distribution("pois", 1e6), stat = 5)), 10000)
  # Every bar that can be seen is still there.
  x <- compare(distribution("pois", 3), distribution("pois", 20), stat = 5)
  expect_gt(sum(x$curves[[1]]$data$y), 0.999)
  expect_gt(sum(x$curves[[2]]$data$y), 0.999)
  expect_true(all(c(0, 5) %in% x$curves[[1]]$data$x))
  on_strict_pdf(expect_silent(visualize.compare(distribution("pois", 3), distribution("norm", 0, 1e6), stat = 5)))
})

test_that("titles name the families, and labels only what differs", {
  text <- function(x) x$plot$labels
  one <- compare(distribution("t", 1), distribution("t", 5), stat = 2, section = "upper")
  expect_equal(text(one)$title$text, "Student's t distribution")
  expect_equal(text(one)$region$text, "P(T >= 2)")
  expect_equal(vapply(text(one)$legend, `[[`, "", "text"), c("df = 1: P = 0.148", "df = 5: P = 0.051"))
  two <- compare(distribution("t", 1), distribution("norm"))
  expect_equal(text(two)$title$text, "Student's t and Normal distributions")
  expect_null(text(two)$region)
  expect_equal(vapply(text(two)$legend, `[[`, "", "text"), c("Student's t, df = 1", "Normal, mu = 0, sd = 1"))
  three <- compare(distribution("t", 1), distribution("norm"), distribution("cauchy"), stat = 100)
  expect_equal(text(three)$title$text, "Student's t, Normal and Cauchy distributions")
  # They do not share a letter, so the general one is used.
  expect_equal(text(three)$region$text, "P(X <= 100)")
  expect_equal(text(three)$legend[[2]]$text, "Normal, mu = 0, sd = 1: P > 0.999")
  expect_equal(text(compare(distribution("norm"), stat = 1000, section = "upper"))$legend[[1]]$text,
               "mu = 0, sd = 1: P is about 0")
})

test_that("unclear requests stop with a message that helps", {
  one <- distribution("norm")
  expect_error(visualize.compare(), "distribution(\"norm\", mu = 0, sd = 1)", fixed = TRUE)
  expect_error(visualize.compare(one, list(0, 1)), "Argument 2 is not a distribution. Write each one like `distribution(", fixed = TRUE)
  expect_error(visualize.compare(norm = list(mu = 0)), "`norm` is not a distribution.", fixed = TRUE)
  expect_error(visualize.compare(one, sections = "upper"), "`sections` is not a distribution.", fixed = TRUE)
  expect_error(do.call(visualize.compare, rep(list(one), 7)), "At most six")
  expect_error(visualize.compare(one, one, stat = 1, section = "tails"), "two statistics")
})

test_that("colors come from the argument, then the option, then a palette that is safe for color blindness", {
  colours <- function(...) compare(distribution("t", 1), distribution("t", 2), ...)$plot$colors
  expect_equal(colours(), c("#1D58A7", "#FF5F05"))
  expect_equal(colours(colors = c("black", "red", "blue")), c("black", "red"))
  old <- options(visualize.colors = c("purple", "gold"))
  on.exit(options(old))
  expect_equal(colours(), c("purple", "gold"))
  expect_error(colours(colors = "red"), "`colors` needs one color per distribution. You supplied 1 for 2.", fixed = TRUE)
  expect_error(colours(colors = c("red", "nope")), "`colors` must be colors")
})

test_that("the option may hold fewer colors than there are distributions", {
  old <- options(visualize.colors = c("navy", "tomato"))
  on.exit(options(old))
  colours <- compare(distribution("t", 1), distribution("t", 5), distribution("norm"))$plot$colors
  # The third one keeps the color it has without the option.
  expect_equal(colours, c("navy", "tomato", "#0090A8"))
  options(visualize.colors = "#ff5f05")
  six <- lapply(1:6, function(df) distribution("t", df))
  expect_length(unique(toupper(do.call(compare, six)$plot$colors)), 6)
})

test_that("a comparison prints as a table and can be drawn again", {
  x <- approximation(stat = 12)
  expect_output(print(x), "Binomial and Normal distributions\nP(X <= 12)", fixed = TRUE)
  expect_output(print(x), "0.868", fixed = TRUE)
  on_strict_pdf(expect_identical(plot(x), x))
})

requests <- list(
  approximation = function(...) visualize.compare(distribution("binom", 20, 0.5), distribution("norm", 10, sqrt(5)), stat = 12, ...),
  curves = function(...) {
    visualize.compare(distribution("t", 1), distribution("t", 5), distribution("norm"), stat = c(-2, 2), section = "tails", ...)
  },
  bars = function(...) {
    visualize.compare(distribution("pois", 3), distribution("binom", 10, 0.3), stat = c(2, 5), strict = c(TRUE, FALSE), ...)
  },
  many_bars = function(...) visualize.compare(distribution("binom", 200, 0.4), distribution("binom", 200, 0.5), ...),
  six = function(...) {
    six <- lapply(c(1, 2, 3, 5, 8, 12), function(df) distribution("chisq", df))
    do.call(visualize.compare, c(six, list(...)))
  },
  one = function(...) visualize.compare(distribution("unif"), ...),
  far_away = function(...) visualize.compare(distribution("norm"), distribution("pois", 2), stat = 1000, section = "upper", ...)
)

test_that("comparisons draw cleanly on CRAN's strict pdf device", {
  for (request in requests) {
    on_strict_pdf(expect_silent(request()))
    on_strict_pdf({
      graphics::par(mfrow = c(2, 2))
      before <- graphics::par(c("mar", "mfrow", "xpd", "cex", "col", "lwd"))
      expect_silent(request())
      expect_equal(graphics::par(c("mar", "mfrow", "xpd", "cex", "col", "lwd")), before)
    })
  }
})

test_that("the legend never covers a curve", {
  for (request in requests) for (panels in list(c(1, 1), c(2, 2))) {
    x <- request(engine = "none")
    entries <- drawn({
      graphics::par(mfrow = panels)
      plot(x)
    }, "C_text")
    expect_length(entries, 1)
    expect_gt(min(entries[[1]][[2]]$y), x$plot$height)
  }
})

test_that("a density without an upper limit stays below the legend", {
  code <- quote(visualize.compare(distribution("chisq", 1), distribution("chisq", 4)))
  legend <- drawn(eval(code), "C_text")[[1]][[2]]$y
  clip <- drawn(eval(code), "C_clip")
  expect_lt(clip[[1]][[5]], min(legend))
  # The rest of the plot is not clipped any more.
  expect_gt(clip[[2]][[5]], max(legend))
})

test_that("a comparison looks the same whatever par(xpd = ) is set to", {
  # clip() used to hide nearly all text after par(xpd = NA).
  page <- function(xpd) {
    pdf_page(function() {
      graphics::par(xpd = xpd)
      approximation(stat = 12, engine = "base")
      expect_identical(graphics::par("xpd"), xpd)
    }, 7, 5)
  }
  expect_identical(page(NA), page(FALSE))
  expect_identical(page(TRUE), page(FALSE))
})

test_that("the legend says which distribution is which", {
  x <- compare(distribution("binom", 20, 0.5), distribution("norm", 10, 2), distribution("norm", 12, 3),
               stat = 12, colors = c("navy", "tomato", "darkgreen"))
  legend <- legend_of(plot(x))
  expect_equal(legend$label, lapply(x$plot$labels$legend, `[[`, "math"))
  expect_equal(legend$colour, c("navy", "tomato", "darkgreen"))
  # A square stands for bars, and a line of the same type for each curve.
  expect_equal(legend$square, c(TRUE, FALSE, FALSE))
  expect_equal(legend$type, c(NA, 2, 3))

  lines <- lines_of(plot(x))
  expect_equal(vapply(lines, `[[`, "", "colour"), c("tomato", "darkgreen"))
  expect_equal(vapply(lines, `[[`, 0, "type"), c(2, 3))
  expect_equal(lines[[1]]$y, dnorm(lines[[1]]$x, 10, 2))
  expect_equal(lines[[2]]$y, dnorm(lines[[2]]$x, 12, 3))
})

test_that("a comparison shades the region of each distribution in its own color", {
  x <- compare(distribution("binom", 20, 0.5), distribution("norm", 10, 2), distribution("norm", 12, 3),
               stat = 12, colors = c("#000080", "#FF6347", "#006400"))
  bars <- bars_of(plot(x))
  expect_length(bars, 1)
  expect_equal(unique(solid(bars[[1]]$fill)), "#000080")
  inside <- bars[[1]]$left + bar_half <= 12
  expect_gt(min(strength(bars[[1]]$fill[inside])), 2 * max(strength(bars[[1]]$fill[!inside])))

  areas <- areas_of(plot(x))
  expect_equal(solid(vapply(areas, `[[`, "", "fill")), c("#FF6347", "#006400"))
  # Areas overlap, so all of them stay see-through, but none of them vanishes.
  expect_true(all(strength(vapply(areas, `[[`, "", "fill")) > 0.05))
  expect_true(all(strength(vapply(areas, `[[`, "", "fill")) < 0.5))
  expect_equal(vapply(areas, function(area) max(area$x), 0), c(12, 12))
  expect_length(areas_of(plot(compare(distribution("norm"), distribution("t", 3)))), 0)
})

test_that("the text and the marks of a comparison stand where they belong", {
  for (x in list(approximation(stat = c(8, 12), strict = c(TRUE, FALSE)), approximation())) {
    text <- graph_text(plot(x))
    labels <- x$plot$labels
    expect_equal(text$title, labels$title$math)
    expect_equal(text$above, labels$region$math)
    expect_equal(text$letter, labels$x$math)
    expect_equal(text$side, labels$y)
  }
  marks <- number_line(approximation(stat = c(8, 12), strict = c(TRUE, FALSE), engine = "base"))
  expect_equal(marks$dots[c("x", "solid")], data.frame(x = c(8, 12), solid = c(FALSE, TRUE)))
  expect_null(marks$arrows)
  labels <- axis_text(approximation(stat = 12, engine = "base"))
  expect_equal(labels$label[labels$bold], "12")
})

test_that("bars of several distributions stand side by side", {
  bars <- drawn(visualize.compare(distribution("pois", 3), distribution("binom", 10, 0.3)), "C_rect")
  left <- lapply(bars, `[[`, 2)
  right <- lapply(bars, `[[`, 4)
  expect_equal(right[[1]], left[[2]])
  expect_equal((left[[1]] + right[[2]]) / 2, round(left[[1]] + 0.4))
})

test_that("bars that overlap stay see-through", {
  bars <- drawn(visualize.compare(distribution("binom", 200, 0.4), distribution("binom", 200, 0.5), stat = 90), "C_rect")
  alpha <- unlist(lapply(bars, function(call) grDevices::col2rgb(call[[6]], alpha = TRUE)["alpha", ]))
  expect_lt(max(alpha), 0.7 * 255)
})

test_that("the legend of a narrow graph uses the full width before it shrinks", {
  # Widths in inches: of the legend, the plot, and the plot with its margins.
  widths <- function(page) {
    legend <- NULL
    original <- base_legend
    local_mocked_bindings(base_legend = function(x, cex, plot = TRUE) {
      out <- original(x, cex, plot)
      legend <<- out$rect$w / diff(graphics::par("usr")[1:2]) * graphics::par("pin")[1]
      out
    })
    on_strict_pdf({
      visualize.compare(distribution("binom", 20, .5), distribution("norm", 10, 2.236), stat = 12)
      list(legend = legend, plot = graphics::par("pin")[1], usable = panel_width())
    }, width = page)
  }
  narrow <- widths(3.4)
  expect_gt(narrow$legend, narrow$plot)
  expect_lte(narrow$legend, narrow$usable)
  wide <- widths(7)
  expect_lt(wide$legend, wide$plot)
})
