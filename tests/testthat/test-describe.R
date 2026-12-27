case <- function(name, stat = cases[[name]]$stat[1], section = "lower", strict = FALSE, params = cases[[name]]$params, ...) {
  describe_plot(visualize.distributions[[name]], stat, params, section, strict, ...)
}
marks_of <- function(...) case(...)$plot$marks
mark <- function(from, to, left, right) data.frame(from = from, to = to, left = left, right = right)

# Axis ------------------------------------------------------------------------

test_that("the axis shows nearly all of a distribution", {
  shown <- function(name, params) {
    w <- case(name, params = params, stat = r_fun("q", name, 0.5))$plot$window
    diff(visualize.distributions[[name]]$probability(w, params))
  }
  for (name in setdiff(names(cases), "cauchy")) expect_gt(shown(name, cases[[name]]$params), 0.97)
  # These lost 12 to 20 percent of their right tail in 4.5.0.
  expect_gt(shown("chisq", list(df = 3)), 0.97)
  expect_gt(shown("gamma", list(alpha = 3, theta = 1)), 0.97)
  expect_gt(shown("f", list(df1 = 5, df2 = 4)), 0.95)
  expect_gt(shown("lnorm", list(meanlog = 3, sdlog = 1)), 0.97)
  expect_gt(shown("logis", list(location = 3, scale = 1)), 0.97)
  expect_gt(shown("cauchy", list(location = 2, scale = 1)), 0.9)
})

test_that("the axis does not run past the values a distribution can take", {
  expect_equal(case("beta")$plot$window, c(0, 1))
  expect_equal(case("unif")$plot$window, c(1, 7))
  expect_equal(case("exp")$plot$window[1], 0)
  expect_equal(case("binom", params = list(3, 0.5), stat = 1)$plot$window, c(-0.5, 3.5))
  expect_equal(case("hyper")$plot$window, c(-0.5, 4.5))
  expect_equal(case("pois")$plot$window[1], -0.5)
})

test_that("the axis zooms in when the distribution fills little of its range", {
  w <- case("binom", params = list(1000, 0.5), stat = 500)$plot$window
  expect_true(w[1] > 400 && w[2] < 600)
  w <- case("beta", params = list(3000, 3000), stat = 0.5)$plot$window
  expect_true(w[1] > 0.4 && w[2] < 0.6)
})

test_that("the axis stretches to a statistic nearby and ignores one far away", {
  z <- list(mu = 0, sd = 1)
  usual <- case("norm", 0, params = z)$plot$window
  # Some room is left past the statistic, so an arrow fits beside its mark.
  room <- 0.05 * (10 - usual[1])
  expect_equal(case("norm", 10, params = z)$plot$window, c(usual[1], 10 + room))
  expect_equal(case("norm", -10, params = z)$plot$window, c(-10 - room, usual[2]))
  expect_equal(case("norm", 1000, params = z)$plot$window, usual)
  expect_equal(case("pois", 20)$plot$window[2], 21.5)
  expect_equal(case("unif", 2, params = list(0, 1))$plot$window, c(0, 2.1))
})

test_that("degenerate and tiny distributions still get an axis", {
  expect_equal(case("binom", 0, params = list(10, 0))$plot$window, c(-0.5, 4.5))
  expect_equal(case("binom", 10, params = list(10, 1))$plot$window, c(5.5, 10.5))
  expect_equal(case("geom", 0, params = list(1))$plot$window, c(-0.5, 4.5))
  expect_equal(case("binom", 1, params = list(1, 0.5))$plot$window, c(-0.5, 1.5))
  w <- case("gamma", 0.1, params = list(0.01, 1))$plot$window
  expect_true(all(is.finite(w)) && w[2] > w[1])
})

test_that("any scale is drawn with the same small amount of data", {
  for (x in list(case("norm", 45000, params = list(50000, 15000)), case("norm", 1e-7, params = list(0, 1e-7)),
                 case("exp", 5000, params = list(1e-4)), case("lnorm", 20, params = list(3, 1)))) {
    expect_lt(nrow(x$data), 1000)
    expect_false(is.unsorted(x$data$x))
  }
})

# Data ------------------------------------------------------------------------

test_that("the shaded data adds up to the probability", {
  for (name in setdiff(names(cases), "cauchy")) for (section in sections) for (strict in c(TRUE, FALSE)) {
    stat <- cases[[name]]$stat
    if (section %in% c("lower", "upper")) stat <- stat[1]
    x <- case(name, stat, section, strict)
    d <- x$data
    shaded <- if (x$type == "discrete") {
      sum(d$y[d$region])
    } else {
      i <- which(d$region[-1] & d$region[-nrow(d)] & diff(d$x) > 0)
      if (section == "tails") i <- i[!(d$x[i] >= stat[1] & d$x[i + 1] <= stat[2])]
      sum(diff(d$x)[i] * (d$y[i] + d$y[i + 1]) / 2)
    }
    # The axis may leave out up to about one percent in the tails.
    expect_lt(abs(shaded - x$probability), 0.012, label = paste("Difference for", name, section, strict))
  }
})

test_that("discrete data has one row per value, shaded by the inequality", {
  d <- case("pois", c(4, 6), "bounded", c(TRUE, FALSE))$data
  expect_equal(d$x, 0:max(d$x))
  expect_equal(d$y, dpois(d$x, 3.5))
  expect_equal(d$x[d$region], 5:6)
  d <- case("wilcox", 6, "upper")$data
  expect_equal(d$x[d$region], 6:max(d$x))
  expect_true(all(d$y > 0))
})

test_that("continuous data has a row at the statistic, so the region ends there", {
  d <- case("norm", 1.96, params = list(0, 1))$data
  expect_equal(max(d$x[d$region]), 1.96)
  d <- case("norm", c(-1, 1), "bounded", params = list(0, 1))$data
  expect_equal(range(d$x[d$region]), c(-1, 1))
})

test_that("< and <= shade the same continuous region", {
  expect_equal(case("norm", 6, strict = TRUE)$data, case("norm", 6)$data)
})

test_that("a density that jumps at the edge of its range drops to zero there", {
  d <- case("unif", 3)$data
  expect_equal(d$y[d$x == 1], c(0, 1 / 6))
  expect_equal(d$y[d$x == 7], c(1 / 6, 0))
  d <- case("exp", 0.3)$data
  expect_equal(d$y[d$x == 0], c(0, 2))
})

test_that("densities without an upper limit are cut at a readable height", {
  expect_lt(case("chisq", 1, params = list(1))$plot$height, 6)
  expect_lt(case("beta", 0.5, params = list(0.5, 0.5))$plot$height, 4)
  expect_lt(case("f", 1, params = list(1, 5))$plot$height, 6)
  expect_lt(case("beta", 0.5, params = list(0.05, 0.05))$plot$height, 4)
  # The cut leaves the rest of the curve easy to see.
  x <- case("chisq", 1, params = list(1))
  expect_gt(dchisq(1, 1) / x$plot$height, 0.1)
  expect_lt(case("chisq", -5, params = list(1))$plot$height, 6)
  expect_equal(case("norm", 0, params = list(0, 1))$plot$height, dnorm(0), tolerance = 1e-3)
})

# Marks -----------------------------------------------------------------------

test_that("an open end marks < and a closed end marks <=", {
  expect_equal(marks_of("pois", c(4, 6), "bounded", c(TRUE, FALSE)), mark(4, 6, "open", "closed"))
  expect_equal(marks_of("pois", c(4, 6), "bounded", c(FALSE, TRUE)), mark(4, 6, "closed", "open"))
  expect_equal(marks_of("norm", c(3, 6), "bounded"), mark(3, 6, "closed", "closed"))
  expect_equal(marks_of("pois", 4, strict = TRUE)$right, "open")
  expect_equal(marks_of("pois", 4, "upper")$left, "closed")
})

test_that("arrows appear only where the distribution goes on past the axis", {
  z <- list(mu = 0, sd = 1)
  w <- case("norm", 1, params = z)$plot$window
  expect_equal(marks_of("norm", 1, params = z), mark(w[1], 1, "arrow", "closed"))
  expect_equal(marks_of("norm", 1, "upper", params = z), mark(1, w[2], "closed", "arrow"))
  # Nothing lies below 0 or above 3 here, so the line stops at the last bar.
  expect_equal(marks_of("binom", 1, params = list(3, 0.5)), mark(-0.4, 1, "end", "closed"))
  expect_equal(marks_of("binom", 1, "upper", params = list(3, 0.5)), mark(1, 3.4, "closed", "end"))
  expect_equal(marks_of("pois", 4, "upper")$right, "arrow")
  expect_equal(marks_of("exp", 1), mark(0, 1, "end", "closed"))
  expect_equal(marks_of("unif", 3, "upper"), mark(3, 7, "closed", "end"))
})

test_that("two tails give two marks", {
  m <- marks_of("norm", c(-1.96, 1.96), "tails", params = list(0, 1))
  expect_equal(m$left, c("arrow", "closed"))
  expect_equal(m$right, c("closed", "arrow"))
  expect_equal(c(m$to[1], m$from[2]), c(-1.96, 1.96))
})

test_that("statistics off the axis or outside the possible values are marked sensibly", {
  z <- list(mu = 0, sd = 1)
  w <- case("norm", 0, params = z)$plot$window
  expect_equal(marks_of("norm", 1000, params = z), mark(w[1], w[2], "arrow", "arrow"))
  expect_equal(marks_of("norm", 1000, "upper", params = z), mark(w[2], w[2], "end", "arrow"))
  expect_equal(marks_of("norm", -1000, params = z), mark(w[1], w[1], "arrow", "end"))
  expect_equal(marks_of("unif", 100, params = list(0, 1)), mark(0, 1, "end", "end"))
  expect_equal(marks_of("pois", -1), mark(-1, -1, "end", "closed"))
  expect_equal(marks_of("norm", 10, "upper", params = z)$right, "arrow")
  expect_equal(nrow(marks_of("unif", 100, "upper", params = list(0, 1))), 0)
})

# Object ----------------------------------------------------------------------

test_that("the description carries the numbers and labels", {
  x <- case("pois", c(6, 4), "bounded", c(FALSE, TRUE))
  expect_s3_class(x, "visualize")
  expect_equal(x$distribution, "Poisson distribution")
  expect_equal(x$params, list(lambda = 3.5))
  expect_equal(x$stat, c(4, 6))
  expect_equal(x$strict, c(TRUE, FALSE))
  expect_equal(x$probability, sum(dpois(5:6, 3.5)))
  expect_equal(c(x$mean, x$variance), c(3.5, 3.5))
  expect_equal(x$plot$labels$x$math, quote(italic(x)))
  expect_equal(x$plot$labels$y, "Probability")
  expect_equal(case("norm")$plot$labels$y, "Probability density")
  expect_equal(case("chisq")$plot$labels$x$math, quote(chi^2))
})

test_that("an entry written by a user needs only the documented fields", {
  weibull <- list(
    type = "continuous", name = "Weibull distribution", variable = "y", varsymbols = c("k", "lambda"), params = 2,
    init = function(params, ...) c(params[[2]] * gamma(1 + 1 / params[[1]]), "Undefined"),
    density = function(x, params, ...) dweibull(x, params[[1]], params[[2]]),
    # Ignores lower.tail, which must not turn the answer upside down.
    probability = function(q, params, ...) pweibull(q, params[[1]], params[[2]]),
    quantile = function(p, params, ...) qweibull(p, params[[1]], params[[2]])
  )
  x <- describe_plot(weibull, 1, list(2, 1.5), "upper", FALSE)
  expect_equal(x$probability, pweibull(1, 2, 1.5, lower.tail = FALSE))
  expect_equal(x$plot$window[1], 0)
  expect_true(is.nan(x$variance))
  expect_match(x$plot$labels$title$text, "Weibull distribution, k = 2, lambda = 1.5", fixed = TRUE)

  weibull$quantile <- NULL
  expect_error(describe_plot(weibull, 1, list(2, 1.5), "upper", FALSE), "`quantile`", fixed = TRUE)
})
