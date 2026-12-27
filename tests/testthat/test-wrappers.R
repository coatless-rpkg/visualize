# The signatures of 4.5.0. Scripts and lecture notes rely on them.
old_signatures <- alist(
  visualize.beta = function(stat = 1, alpha = 3, beta = 2, section = "lower") NULL,
  visualize.binom = function(stat = 1, size = 3, prob = .5, section = "lower", strict = FALSE) NULL,
  visualize.cauchy = function(stat = 1, location = 2, scale = 1, section = "lower") NULL,
  visualize.chisq = function(stat = 1, df = 3, section = "lower") NULL,
  visualize.exp = function(stat = 1, theta = 1, section = "lower") NULL,
  visualize.f = function(stat = 1, df1 = 5, df2 = 4, section = "lower") NULL,
  visualize.gamma = function(stat = 1, alpha = 1, theta = 1, section = "lower") NULL,
  visualize.geom = function(stat = 1, prob = .3, section = "lower", strict = FALSE) NULL,
  visualize.hyper = function(stat = 1, m = 5, n = 4, k = 2, section = "lower", strict = FALSE) NULL,
  visualize.lnorm = function(stat = 1, meanlog = 3, sdlog = 1, section = "lower") NULL,
  visualize.logis = function(stat = 1, location = 3, scale = 1, section = "lower") NULL,
  visualize.nbinom = function(stat = 1, size = 6, prob = .5, section = "lower", strict = FALSE) NULL,
  visualize.norm = function(stat = 1, mu = 0, sd = 1, section = "lower") NULL,
  visualize.pois = function(stat = 1, lambda = 3.5, section = "lower", strict = FALSE) NULL,
  visualize.t = function(stat = 1, df = 3, section = "lower") NULL,
  visualize.unif = function(stat = 1, a = 0, b = 1, section = "lower") NULL,
  visualize.wilcox = function(stat = 1, m = 7, n = 3, section = "lower") NULL
)

test_that("existing arguments keep their names, order and defaults", {
  for (name in names(old_signatures)) {
    old <- as.list(formals(eval(old_signatures[[name]])))
    new <- as.list(formals(getExportedValue("visualize", name)))
    expect_equal(new[seq_along(old)], old, info = name)
  }
})

test_that("new arguments leave shortened ones working", {
  # The README has called it this way for years.
  expect_equal(visualize.binom(stat = 9, size = 20, p = 0.5, engine = "none")$probability, pbinom(9, 20, 0.5))
  for (name in names(old_signatures)) {
    added <- setdiff(names(formals(getExportedValue("visualize", name))), names(formals(eval(old_signatures[[name]]))))
    expect_false(any(startsWith(added, "p")), info = name)
  }
})

test_that("every function passes all of its parameters on", {
  for (name in names(cases)) {
    f <- getExportedValue("visualize", paste0("visualize.", name))
    x <- do.call(f, c(list(cases[[name]]$stat[1]), cases[[name]]$params, list(engine = "none")))
    expect_equal(x$params, cases[[name]]$params, info = name)
    expect_equal(x$probability, r_fun("p", name, cases[[name]]$stat[1]), info = name)
  }
})

test_that("the logistic scale is used", {
  # 4.5.0 passed the location twice.
  expect_equal(visualize.logis(1, location = 4, scale = 2, engine = "none")$probability, plogis(1, 4, 2))
})

test_that("the Wilcoxon distribution is discrete and accepts strict", {
  x <- visualize.wilcox(1, m = 7, n = 3, section = "upper", engine = "none")
  expect_equal(x$type, "discrete")
  expect_equal(x$probability, 1 - pwilcox(0, 7, 3))
  expect_equal(visualize.wilcox(1, 7, 3, "upper", strict = TRUE, engine = "none")$probability, 1 - pwilcox(1, 7, 3))
})

test_that("visualize.it() runs with its own defaults", {
  x <- visualize.it(engine = "none")
  expect_equal(x$section, "bounded")
  expect_equal(x$probability, pnorm(1) - pnorm(0))
  expect_equal(visualize.it("norm", stat = 1, engine = "none")$section, "lower")
})

test_that("documented calls of visualize.it() keep working", {
  run <- function(...) visualize.it(..., engine = "none")$probability
  expect_equal(run(dist = "norm", stat = 1, list(mu = 3, sd = 2), section = "lower"), pnorm(1, 3, 2))
  expect_equal(run(dist = "norm", stat = 1, list(mu = 3, sd = 2), section = "upper"), 1 - pnorm(1, 3, 2))
  expect_equal(run(dist = "norm", stat = c(-1, 1), list(mu = 0, sd = 1), section = "bounded"), diff(pnorm(c(-1, 1))))
  expect_equal(run(dist = "gamma", stat = 2, params = list(alpha = 2, beta = 1), section = "upper"), 1 - pgamma(2, 2, 1))
  expect_equal(run("binom", stat = 2, params = list(n = 4, p = .5)), pbinom(2, 4, .5))
  expect_equal(run(dist = "binom", stat = 2, params = list(size = 4, prob = .5), section = "lower", strict = TRUE), pbinom(1, 4, .5))
  expect_equal(run(dist = "geom", stat = c(2, 4), params = list(prob = .75), section = "bounded", strict = c(0, 1)), sum(dgeom(2:3, .75)))
  expect_equal(run("NORM", stat = 1), pnorm(1))
})

test_that("an unknown distribution lists the ones that exist", {
  expect_error(visualize.it("normal", 1), "\"normal\" is not a supported distribution.*norm")
  expect_error(visualize.it(NULL, 1), "the name of one distribution in quotes.*norm")
  expect_error(visualize.it(norm, 1), "in quotes")
})

test_that("colors come from the argument, then the option, then Illinois blue and orange (#11)", {
  colours <- function(...) unlist(visualize.norm(1, ..., engine = "none")$plot[c("fill", "outline")], use.names = FALSE)
  expect_equal(colours(), c("#13294B", "#FF5F05"))
  expect_equal(colours(fill = "seagreen", outline = "gold"), c("seagreen", "gold"))
  old <- options(visualize.fill = "purple", visualize.outline = "black")
  on.exit(options(old))
  expect_equal(colours(), c("purple", "black"))
  expect_equal(colours(fill = "seagreen"), c("seagreen", "black"))
  expect_error(colours(fill = "not a color"), "`fill` must be one color")
  expect_error(colours(outline = c("red", "blue")), "`outline` must be one color")
})

test_that("the engine is checked", {
  expect_error(visualize.norm(1, engine = "lattice"), "`engine` must be one of")
  old <- options(visualize.engine = "none")
  on.exit(options(old))
  expect_s3_class(visualize.norm(1), "visualize")
})

test_that("two tails on a lopsided distribution come with a hint", {
  expect_message(visualize.f(c(0.5, 3), section = "tails", engine = "none"), "not symmetric")
  expect_message(visualize.norm(c(-1, 1), section = "tails", engine = "none"), NA)
  expect_message(visualize.logis(c(2, 4), section = "tails", engine = "none"), NA)
  expect_message(visualize.unif(c(.2, .8), section = "tails", engine = "none"), NA)
  expect_message(visualize.f(1, engine = "none"), NA)
  # The check sees the parameters in order, also when they were given by name.
  entry <- visualize.distributions$beta
  entry$symmetric <- function(params) params[[1]] == 4
  expect_message(visualize.continuous(entry, c(.2, .8), list(beta = 2, alpha = 4), "tails", engine = "none"), NA)
})

test_that("the low-level functions draw entries directly", {
  norm <- visualize.distributions$norm
  expect_equal(visualize.continuous(norm, c(0, 1), list(1, 1), "bounded", engine = "none")$probability, pnorm(0) - pnorm(-1))
  pois <- visualize.distributions$pois
  expect_equal(visualize.discrete(pois, 4, list(3.5), "lower", 1, engine = "none")$probability, ppois(3, 3.5))
  expect_error(visualize.continuous(pois, 1, list(3.5)), "visualize.discrete()", fixed = TRUE)
  expect_error(visualize.discrete(norm, 1, list(0, 1)), "visualize.continuous()", fixed = TRUE)
})
