text_of <- function(name, stat, section = "lower", strict = FALSE, params = cases[[name]]$params) {
  dist <- visualize.distributions[[name]]
  params <- check_params(dist, params)
  request <- check_request(stat, section, strict)
  statement(dist, params, request$stat, request$section, request$strict)$text
}

test_that("numbers read the way people write them", {
  expect_identical(number_text(1.96), "1.96")
  expect_identical(number_text(-1.96), "-1.96")
  expect_identical(number_text(0), "0")
  expect_identical(number_text(.5), "0.5")
  expect_identical(number_text(0.1 + 0.2), "0.3")
  expect_identical(number_text(100000), "100000")
  expect_identical(number_text(1.959964), "1.959964")
  expect_identical(number_text(7.6198530e-24, 3), "7.62e-24")
  expect_identical(number_text(1.5e-5), "1.5e-05")
  expect_identical(number_text(225000000, 3), "2.25e+08")
})

test_that("rounding never drops digits in front of the decimal point", {
  expect_identical(number_text(1234.56, 3), "1235")
  expect_identical(number_text(12.3456, 3), "12.3")
  expect_identical(number_text(0.123456, 3), "0.123")
})

test_that("typed numbers are shown in full, computed ones with four digits", {
  typed <- c("1.96", "1234.56", "0.0512345", "120000", "123456.78", "1000000.5", "0.12345678")
  expect_equal(vapply(as.numeric(typed), number_text, ""), typed)
  computed <- c(sqrt(5), 1 / 3, stats::qnorm(0.975), 1e5 * pi, 0.1 * 3)
  expect_equal(vapply(computed, number_text, ""), c("2.236", "0.3333", "1.96", "314159", "0.3"))
})

test_that("numbers are typeset with a real minus sign and powers of ten", {
  expect_identical(number_math(1.96), "1.96")
  expect_identical(number_math(-1.96), call("-", "1.96"))
  expect_equal(number_math(7.6198530e-24, 3), quote("7.62" %*% 10^-24), ignore_attr = TRUE)
  expect_equal(number_math(-2.5e8, 3), call("-", quote("2.5" %*% 10^8)), ignore_attr = TRUE)
  expect_equal(number_math(1e-7), quote(10^-7), ignore_attr = TRUE)
})

test_that("each section spells out its own statement", {
  expect_identical(text_of("pois", 4), "P(X <= 4) = 0.725")
  expect_identical(text_of("pois", 4, strict = TRUE), "P(X < 4) = 0.537")
  expect_identical(text_of("pois", 4, "upper"), "P(X >= 4) = 0.463")
  expect_identical(text_of("pois", 4, "upper", TRUE), "P(X > 4) = 0.275")
  expect_identical(text_of("pois", c(4, 6), "bounded", c(TRUE, FALSE)), "P(4 < X <= 6) = 0.209")
  expect_identical(text_of("pois", c(4, 6), "bounded", c(FALSE, TRUE)), "P(4 <= X < 6) = 0.321")
  expect_identical(text_of("pois", c(1, 6), "tails", c(FALSE, TRUE)), "P(X <= 1) + P(X > 6) = 0.201")
})

test_that("a region that starts and ends at the same value is that value", {
  expect_identical(text_of("pois", c(4, 4), "bounded"), "P(X = 4) = 0.189")
  expect_identical(text_of("norm", c(1, 1), "bounded", params = list(mu = 0, sd = 1)), "P(Z = 1) = 0")
  expect_identical(text_of("pois", c(4, 4), "bounded", c(TRUE, FALSE)), "P(4 < X <= 4) = 0")
})

test_that("two tails that share a value are one event, not a sum", {
  expect_identical(text_of("binom", c(2, 2), "tails", params = list(4, .5)), "P(X <= 2 or X >= 2) = 1")
  expect_identical(text_of("binom", c(2, 2), "tails", TRUE, list(4, .5)), "P(X < 2) + P(X > 2) = 0.625")
  label <- region_label(visualize.distributions$binom, list(4, .5), c(2, 2), "tails", c(FALSE, FALSE))
  expect_match(deparse1(label$math), 'italic(X) <= "2", " or ", italic(X) >= "2"', fixed = TRUE)
  expect_silent(draws(label$math))
})

test_that("the random variable has the letter used in textbooks", {
  z <- list(mu = 0, sd = 1)
  expect_identical(text_of("norm", 1.96, params = z), "P(Z <= 1.96) = 0.975")
  expect_match(text_of("norm", 1.96, params = list(mu = 0, sd = 2)), "P(X <=", fixed = TRUE)
  expect_match(text_of("t", 1), "P(T <=", fixed = TRUE)
  expect_match(text_of("f", 1), "P(F <=", fixed = TRUE)
  expect_match(text_of("chisq", 1), "P(chi^2 <=", fixed = TRUE)
  expect_match(text_of("wilcox", 1), "P(W <=", fixed = TRUE)
  expect_match(text_of("lnorm", 1), "P(X <=", fixed = TRUE)
})

test_that("a probability never rounds to a false 0 or 1", {
  z <- list(mu = 0, sd = 1)
  expect_identical(text_of("norm", 3.5, params = z), "P(Z <= 3.5) > 0.999")
  expect_identical(text_of("norm", 10, "upper", params = z), "P(Z >= 10) = 7.62e-24")
  expect_identical(text_of("binom", 12), "P(X <= 12) = 1")
  expect_identical(text_of("binom", 13, "upper"), "P(X >= 13) = 0")
  expect_identical(text_of("binom", 0, "upper"), "P(X >= 0) = 1")
  expect_identical(text_of("pois", c(4, 5), "bounded", TRUE), "P(4 < X < 5) = 0")
  expect_identical(text_of("norm", 0, "upper", params = z), "P(Z >= 0) = 0.5")
  # Too small for a computer to tell from zero, but not impossible.
  expect_identical(text_of("norm", 1000, "upper", params = z), "P(Z >= 1000) is about 0")
  expect_identical(text_of("norm", 1000, params = z), "P(Z <= 1000) > 0.999")
  expect_identical(text_of("pois", 1000, "upper", TRUE), "P(X > 1000) is about 0")
  expect_identical(text_of("unif", 100, "upper"), "P(X >= 100) = 0")
  expect_identical(text_of("unif", 100), "P(X <= 100) = 1")
  expect_identical(text_of("exp", c(-2, -1), "bounded"), "P(-2 <= X <= -1) = 0")
  expect_silent(draws(statement(visualize.distributions$norm, z, 1000, "upper", FALSE)$math))
})

test_that("titles name the distribution and its parameters", {
  title <- function(name, params = cases[[name]]$params) title_label(visualize.distributions[[name]], params)
  expect_identical(title("pois")$text, "Poisson distribution, lambda = 3.5")
  expect_identical(title("hyper")$text, "Hypergeometric distribution, m = 14, n = 5, k = 4")
  expect_match(deparse1(title("pois")$math), "lambda == \"3.5\"", fixed = TRUE)
  expect_match(deparse1(title("hyper")$math), "italic(m) == \"14\", italic(n) == \"5\", italic(k) == \"4\"", fixed = TRUE)
  expect_match(deparse1(title("f")$math), "df[1] == \"6\", df[2] == \"11\"", fixed = TRUE)
  expect_match(deparse1(title("lnorm")$math), "mu[log] == \"1\", sigma[log] == \"0.5\"", fixed = TRUE)
})

test_that("mean and variance say when they are infinite or undefined", {
  expect_identical(moments_label(3.5, 3.5)$text, "mean = 3.5, variance = 3.5")
  expect_identical(moments_label(NaN, NaN)$text, "mean undefined, variance undefined")
  # A parameter keeps its spelling, and everything computed gets four digits.
  expect_identical(moments_label(100.25, 225, list(100.25, 15))$text, "mean = 100.25, variance = 225")
  expect_identical(moments_label(10, 2.236^2, list(10, 2.236))$text, "mean = 10, variance = 5")
  expect_identical(moments_label(7, 123.4^2, list(7, 123.4))$text, "mean = 7, variance = 15228")
  expect_identical(moments_label(2 / 3, 2 / 9)$text, "mean = 0.6667, variance = 0.2222")
  expect_identical(moments_label(0, Inf)$text, "mean = 0, variance = infinity")
  expect_match(deparse1(moments_label(0, Inf)$math), "sigma^2 == infinity", fixed = TRUE)
  expect_match(deparse1(moments_label(100.25, 2 / 9, list(100.25))$math), "mu == \"100.25\", ~~sigma^2 == \"0.2222\"", fixed = TRUE)
})

test_that("the mean of a narrow distribution gets the digits it needs", {
  moments <- function(...) visualize.it(..., engine = "none")$plot$labels$moments
  expect_identical(moments("unif", 2026.2, list(2026, 2027))$text, "mean = 2026.5, variance = 0.08333")
  expect_match(deparse1(moments("unif", 2026.2, list(2026, 2027))$math), "mu == \"2026.5\"", fixed = TRUE)
  expect_match(moments("unif", 1, list(1000000, 1000001))$text, "mean = 1000000.5,", fixed = TRUE)
  expect_match(moments("lnorm", 148, list(5, 0.0001))$text, "mean = 148.413,", fixed = TRUE)
  # Elsewhere four digits are enough.
  expect_match(moments("binom", 700, list(1234, 0.5678))$text, "mean = 700.7,", fixed = TRUE)
  # No spread at all, and none that is known.
  expect_match(moments("binom", 1, list(3, 1))$text, "mean = 3, variance = 0", fixed = TRUE)
  expect_match(moments("f", 1, list(3, 3.3))$text, "mean = 2.538, variance = infinity", fixed = TRUE)
})

test_that("symbols from custom entries are used as written when they are not plotmath", {
  expect_identical(symbol_math("mu"), quote(mu))
  expect_identical(symbol_math("X"), quote(italic(X)))
  expect_identical(symbol_math("not a symbol"), "not a symbol")
})

test_that("every label can be drawn on CRAN's strict pdf device", {
  for (name in names(cases)) {
    dist <- visualize.distributions[[name]]
    params <- cases[[name]]$params
    expect_silent(draws(title_label(dist, params)$math))
    m <- dist$init(params)
    expect_silent(draws(moments_label(m[[1]], m[[2]])$math))
    for (section in sections) for (strict in c(TRUE, FALSE)) {
      stat <- cases[[name]]$stat
      if (section %in% c("lower", "upper")) stat <- stat[1]
      expect_silent(draws(statement(dist, params, stat, section, rep(strict, length(stat)))$math))
    }
  }
  expect_silent(draws(moments_label(0, Inf)$math))
  expect_silent(draws(moments_label(NaN, NaN)$math))
  expect_silent(draws(number_math(-7.62e-24)))
})
