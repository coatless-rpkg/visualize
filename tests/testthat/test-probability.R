# Adds up a pmf or measures a cdf independently of the package.
expected_probability <- function(name, section, strict) {
  s <- cases[[name]]$stat
  s1 <- if (section == "upper") s[2] else s[1]
  if (!name %in% discrete) {
    cdf <- function(q) r_fun("p", name, q)
    return(switch(section,
      lower = cdf(s1), upper = 1 - cdf(s1),
      bounded = cdf(s[2]) - cdf(s[1]), tails = cdf(s[1]) + 1 - cdf(s[2])
    ))
  }
  x <- 0:2000
  d <- r_fun("d", name, x)
  below <- function(s, strict) if (strict) x < s else x <= s
  above <- function(s, strict) if (strict) x > s else x >= s
  sum(d[switch(section,
    lower = below(s1, strict[1]), upper = above(s1, strict[1]),
    bounded = above(s[1], strict[1]) & below(s[2], strict[2]),
    tails = below(s[1], strict[1]) | above(s[2], strict[2])
  )])
}

probability <- function(name, stat, params = cases[[name]]$params, section = "lower", strict = FALSE) {
  request <- check_request(stat, section, strict)
  dist <- visualize.distributions[[name]]
  region_probability(dist, check_params(dist, params), request$stat, request$section, request$strict)
}

test_that("every distribution, section and inequality gives the right probability", {
  for (name in names(cases)) for (section in sections) {
    for (strict in list(c(FALSE, FALSE), c(TRUE, FALSE), c(FALSE, TRUE), c(TRUE, TRUE))) {
      stat <- cases[[name]]$stat
      if (section == "lower") stat <- stat[1]
      if (section == "upper") stat <- stat[2]
      expect_equal(
        probability(name, stat, section = section, strict = strict),
        expected_probability(name, section, strict),
        info = paste(name, section, paste(strict, collapse = " "))
      )
    }
  }
})

test_that("strict accepts 0 and 1 and applies one value to both sides", {
  expect_equal(probability("pois", c(4, 6), section = "bounded", strict = c(1, 0)), sum(dpois(5:6, 3.5)))
  expect_equal(probability("pois", c(4, 6), section = "bounded", strict = 1), dpois(5, 3.5))
  expect_equal(probability("pois", c(4, 6), section = "bounded", strict = TRUE), dpois(5, 3.5))
})

test_that("discrete statistics between two values are not rounded", {
  expect_equal(probability("pois", 2.7), ppois(2, 3.5))
  expect_equal(probability("pois", 2.7, strict = TRUE), ppois(2, 3.5))
  expect_equal(probability("pois", 2.7, section = "upper"), 1 - ppois(2, 3.5))
  expect_equal(probability("pois", 2.7, section = "upper", strict = TRUE), 1 - ppois(2, 3.5))
  # 0.1 * 3 * 10 is a hair above 3 on a computer, and still means 3.
  expect_equal(probability("pois", 0.1 * 3 * 10, section = "upper"), 1 - ppois(2, 3.5))
  expect_equal(probability("pois", 0.1 * 3 * 10, strict = TRUE), ppois(2, 3.5))
})

test_that("far tails keep their value instead of rounding to zero", {
  z <- list(mu = 0, sd = 1)
  expect_equal(probability("norm", 10, z, "upper"), pnorm(-10), tolerance = 1e-12)
  expect_equal(probability("norm", c(9, 10), z, "bounded"), pnorm(-9) - pnorm(-10), tolerance = 1e-12)
  expect_equal(probability("pois", 60, list(lambda = 3.5), "upper"), ppois(59, 3.5, lower.tail = FALSE), tolerance = 1e-12)
})

test_that("statistics in the wrong order are sorted together with their inequality", {
  request <- check_request(c(6, 4), "bounded", c(TRUE, FALSE))
  expect_equal(request$stat, c(4, 6))
  expect_equal(request$strict, c(FALSE, TRUE))
  expect_equal(probability("norm", c(6, 3), section = "bounded"), probability("norm", c(3, 6), section = "bounded"))
})

test_that("an empty region has probability zero", {
  expect_identical(probability("pois", c(4, 5), section = "bounded", strict = TRUE), 0)
  expect_identical(probability("pois", c(3, 3), section = "bounded", strict = c(TRUE, FALSE)), 0)
  expect_identical(probability("norm", c(3, 3), section = "bounded"), 0)
  expect_equal(probability("pois", c(3, 3), section = "bounded"), dpois(3, 3.5))
})

test_that("two tails that share a value count it once", {
  # P(X <= 2) + P(X >= 2) would be 1.375.
  tails <- function(...) probability("binom", c(2, 2), list(4, .5), "tails", ...)
  expect_identical(tails(), 1)
  expect_equal(tails(strict = c(TRUE, FALSE)), 1)
  expect_equal(tails(strict = TRUE), 1 - dbinom(2, 4, .5))
  expect_identical(probability("norm", c(2, 2), section = "tails"), 1)
})

named <- function(...) {
  given <- list(...)
  check_params(visualize.distributions[[given[[1]]]], given[-1])
}

test_that("parameters go by their name, or by their place without one", {
  expect_equal(named("norm", 3, 2), list(mu = 3, sd = 2))
  expect_equal(named("norm", sd = 2, mu = 3), list(mu = 3, sd = 2))
  expect_equal(named("norm", sd = 2, 3), list(mu = 3, sd = 2))
  expect_equal(named("hyper", n = 5, 14, 4), list(m = 14, n = 5, k = 4))
  expect_equal(check_params(visualize.distributions$norm, c(sd = 2, mu = 3)), list(mu = 3, sd = 2))
  expect_error(named("norm", 1), "needs 2 parameters: `mu`, `sd`", fixed = TRUE)
  expect_error(named("norm", mu = 1, sd = "a"), "`sd`", fixed = TRUE)
  expect_error(named("norm", mu = 1, mean = 2), "`mu` was given more than once", fixed = TRUE)
})

test_that("the names of R's functions and the letters of the title work, too", {
  for (name in names(cases)) {
    expect_silent(params <- do.call(named, c(name, rev(cases[[name]]$args))))
    expect_equal(params, cases[[name]]$params, info = name)
  }
  expect_silent(expect_equal(named("norm", sigma = 2, mu = 3), list(mu = 3, sd = 2)))
  expect_silent(expect_equal(named("nbinom", p = 0.5, r = 3), list(size = 3, prob = 0.5)))
  # Both of these were in the help of 4.5.0.
  expect_silent(expect_equal(named("binom", n = 4, p = .5), list(size = 4, prob = .5)))
  expect_silent(expect_equal(named("gamma", alpha = 2, beta = 1), list(alpha = 2, theta = 1)))
})

test_that("a name that is not known comes with a warning that says how the values were used", {
  # Theta is a rate, so taking a scale for it changes the answer.
  expect_warning(params <- named("gamma", shape = 2, scale = 3),
                 "Gamma distribution has no parameter `scale`. The values were used as alpha = 2, theta = 3.", fixed = TRUE)
  expect_equal(params, list(alpha = 2, theta = 3))
  expect_warning(named("norm", SD = 2, MU = 10),
                 "no parameters `SD`, `MU`. The values were used as mu = 2, sd = 10.", fixed = TRUE)
  expect_warning(params <- named("norm", sd = 2, average = 10), "`average`", fixed = TRUE)
  expect_equal(params, list(mu = 10, sd = 2))
})

test_that("unclear requests stop with a message that says what to supply", {
  expect_error(check_request(c(1, 2), "lower", FALSE), "one statistic")
  expect_error(check_request(c(1, 2), "upper", FALSE), "one statistic")
  expect_error(check_request(1, "bounded", FALSE), "two statistics")
  expect_error(check_request(1, "tails", FALSE), "two statistics")
  expect_error(check_request(1:3, "bounded", FALSE), "two statistics")
  expect_error(check_request(1, "left", FALSE), "`section` must be one of")
  expect_error(check_request("a", "lower", FALSE), "`stat` must be")
  expect_error(check_request(NA, "lower", FALSE), "`stat` must be")
  expect_error(check_request(Inf, "lower", FALSE), "`stat` must be")
  expect_error(check_request(1, "lower", NA), "`strict` must be")
  expect_error(check_request(1, "lower", 2), "`strict` must be")
  expect_error(check_request(c(1, 2), "bounded", c(TRUE, TRUE, TRUE)), "`strict` must be")
})
