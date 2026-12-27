test_that("every supported distribution is in the table", {
  expect_setequal(names(visualize.distributions), names(cases))
})

test_that("density, probability and quantile match R's own functions", {
  p <- c(0.01, 0.2, 0.5, 0.8, 0.99)
  for (name in names(cases)) {
    dist <- visualize.distributions[[name]]
    params <- cases[[name]]$params
    q <- r_fun("q", name, p)
    expect_equal(dist$quantile(p, params), q, info = name)
    expect_equal(dist$density(q, params), r_fun("d", name, q), info = name)
    expect_equal(dist$probability(q, params), r_fun("p", name, q), info = name)
    expect_equal(dist$probability(q, params, lower.tail = FALSE), r_fun("p", name, q, lower.tail = FALSE), info = name)
  }
})

test_that("mean and variance match the distribution they describe (#15)", {
  moment <- function(name, f) {
    if (name %in% discrete) {
      x <- 0:400
      return(sum(f(x) * r_fun("d", name, x)))
    }
    # Integrating over probabilities keeps every distribution on (0, 1).
    stats::integrate(function(p) f(r_fun("q", name, p)), 0, 1, rel.tol = 1e-9, subdivisions = 2000)$value
  }
  for (name in setdiff(names(cases), "cauchy")) {
    m <- unname(visualize.distributions[[name]]$init(cases[[name]]$params))
    mu <- moment(name, function(x) x)
    expect_equal(m[[1]], mu, tolerance = 1e-5, info = name)
    expect_equal(m[[2]], moment(name, function(x) (x - mu)^2), tolerance = 1e-4, info = name)
  }
})

test_that("theta is a rate, as reported in #15", {
  expect_equal(unname(visualize.distributions$exp$init(list(theta = 2))), c(0.5, 0.25))
  expect_equal(unname(visualize.distributions$gamma$init(list(alpha = 3, theta = 2))), c(1.5, 0.75))
})

test_that("moments that do not exist or are infinite are reported that way", {
  init <- function(name, ...) unname(visualize.distributions[[name]]$init(list(...)))
  expect_identical(init("cauchy", 2, 1), c(NaN, NaN))
  expect_identical(init("t", 1), c(NaN, NaN))
  expect_identical(init("t", 2), c(0, Inf))
  expect_equal(init("t", 3), c(0, 3))
  expect_identical(init("f", 5, 2), c(Inf, NaN))
  expect_equal(init("f", 5, 4), c(2, Inf))
  expect_true(all(is.finite(init("f", 5, 5))))
})

test_that("the support is where the distribution lives", {
  support <- function(name) visualize.distributions[[name]]$support(cases[[name]]$params)
  for (name in names(cases)) {
    s <- support(name)
    q <- r_fun("q", name, c(0, 1))
    expect_equal(s, q, info = name)
  }
})

test_that("symmetric distributions are flagged", {
  symmetric <- function(name, params = cases[[name]]$params) visualize.distributions[[name]]$symmetric(params)
  expect_true(all(vapply(c("norm", "t", "cauchy", "logis", "unif", "wilcox"), symmetric, NA)))
  expect_false(any(vapply(c("chisq", "exp", "f", "gamma", "lnorm", "pois", "geom", "nbinom"), symmetric, NA)))
  expect_true(symmetric("beta", list(2, 2)))
  expect_false(symmetric("beta", list(2, 3)))
  expect_true(symmetric("binom", list(5, 0.5)))
  expect_false(symmetric("binom", list(5, 0.3)))
})

test_that("invalid parameters stop with the name of the argument at fault", {
  bad <- list(
    list("beta", list(0, 1), "`alpha`"), list("beta", list(1, -1), "`beta`"),
    list("binom", list(0, 0.5), "`size`"), list("binom", list(2.5, 0.5), "`size`"), list("binom", list(3, 1.2), "`prob`"),
    list("cauchy", list(0, 0), "`scale`"), list("chisq", list(0), "`df`"),
    list("exp", list(-1), "`theta`"), list("f", list(0, 3), "`df1`"), list("f", list(3, 0), "`df2`"),
    list("gamma", list(0, 1), "`alpha`"), list("gamma", list(1, 0), "`theta`"),
    list("geom", list(0), "`prob`"), list("hyper", list(-1, 2, 1), "`m`"), list("hyper", list(1, -2, 1), "`n`"),
    list("hyper", list(3, 2, 6), "`k`"), list("lnorm", list(0, 0), "`sdlog`"), list("logis", list(0, -1), "`scale`"),
    list("nbinom", list(0, 0.5), "`size`"), list("nbinom", list(3, 0), "`prob`"), list("norm", list(0, 0), "`sd`"),
    list("pois", list(0), "`lambda`"), list("t", list(0), "`df`"), list("unif", list(2, 2), "`a`"),
    list("wilcox", list(0, 2), "`m`"), list("wilcox", list(2, 1.5), "`n`")
  )
  for (b in bad) {
    dist <- visualize.distributions[[b[[1]]]]
    expect_error(dist$init(b[[2]]), b[[3]], fixed = TRUE, info = paste(b[[1]], b[[3]]))
    expect_error(dist$density(1, b[[2]]), b[[3]], fixed = TRUE, info = paste(b[[1]], b[[3]]))
  }
})

test_that("each entry keeps the documented fields and carries the wrapper's defaults", {
  fields <- c("type", "name", "variable", "varsymbols", "params", "init", "density", "probability", "quantile")
  for (name in names(cases)) {
    dist <- visualize.distributions[[name]]
    expect_true(all(fields %in% names(dist)), info = name)
    expect_length(dist$varsymbols, dist$params)
    expect_named(dist$defaults, names(cases[[name]]$params))
    wrapper <- formals(getExportedValue("visualize", paste0("visualize.", name)))
    expect_equal(dist$defaults, as.list(wrapper)[names(dist$defaults)], info = name)
    expect_identical(dist$type, if (name %in% discrete) "discrete" else "continuous")
  }
})
