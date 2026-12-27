test_that("visualize.app() names the packages it needs", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  expect_error(visualize.app(), "needs the shiny and bslib packages", fixed = TRUE)
  expect_error(visualize.app(), "install.packages(c(\"shiny\", \"bslib\"))", fixed = TRUE)

  local_mocked_bindings(has_package = function(pkg) pkg == "shiny")
  expect_error(visualize.app(), "needs the bslib package. Install it with install.packages(\"bslib\")", fixed = TRUE)
})

test_that("visualize.app() returns the app that ships with the package", {
  skip_without_app()
  app <- visualize.app(launch.browser = FALSE, port = 4242)
  expect_s3_class(app, "shiny.appobj")
  expect_identical(app$options[c("launch.browser", "port", "host")],
                   list(launch.browser = FALSE, port = 4242, host = "127.0.0.1"))
})

test_that("the page shows the icon, and every file it asks for exists", {
  skip_without_app()
  request <- list2env(list(REQUEST_METHOD = "GET", PATH_INFO = "/", QUERY_STRING = "", HTTP_HOST = "localhost"))
  page <- visualize.app()$httpHandler(request)$content
  asked <- function(pattern) regmatches(page, gregexpr(pattern, page, perl = TRUE))[[1]]
  icon <- asked("<link[^>]*rel=\"icon\"[^>]*>|<img[^>]*>")
  expect_length(icon, 2)
  expect_match(icon, "\"icon.svg\"", fixed = TRUE)
  # The name stands right next to it, so a screen reader should skip the picture.
  expect_match(icon[2], "alt=\"\"", fixed = TRUE)

  files <- asked("(?<=src=\"|href=\")[a-z-]+[.][a-z]+(?=\")")
  expect_true(all(c("icon.svg", "app.css", "app.js") %in% files))
  www <- system.file("visualize-app", "www", package = "visualize")
  for (file in unique(files)) expect_true(file.exists(file.path(www, file)), info = file)
})

# Text ------------------------------------------------------------------------

test_that("the app splits a statement into the region and its value", {
  app <- load_app()
  x <- visualize.norm(c(-1.96, 1.96), section = "tails", engine = "none")
  expect_identical(app$region_text(x), "P(Z ≤ -1.96) + P(Z ≥ 1.96)")
  expect_identical(app$value_text(x), "0.05")

  expect_identical(app$value_text(visualize.norm(9, engine = "none")), "> 0.999")
  expect_identical(app$value_text(visualize.norm(-60, engine = "none")), "≈ 0")
  expect_identical(app$value_text(visualize.unif(2, engine = "none")), "1")
})

test_that("the app puts a probability into words", {
  in_words <- load_app()$in_words
  say <- function(...) in_words(visualize.it(..., engine = "none"))
  normal <- list(mu = 0, sd = 1)
  coins <- list(size = 4, prob = .5)

  expect_identical(say("norm", 1.96, normal), "97.5% of all values are at most 1.96.")
  expect_identical(say("norm", 1.96, normal, "upper"), "2.5% of all values are at least 1.96.")
  expect_identical(say("norm", c(-1, 1), normal, "bounded"), "68.3% of all values are between -1 and 1.")
  expect_identical(say("norm", c(-1.96, 1.96), normal, "tails"), "5% of all values are at most -1.96 or at least 1.96.")
  expect_identical(say("norm", 123456.78, list(mu = 120000, sd = 5000)), "75.5% of all values are at most 123456.78.")

  # A discrete value can sit right on the edge, so the words are exact.
  expect_identical(say("binom", 3, coins, strict = 1), "68.8% of all values are below 3.")
  expect_identical(say("binom", 3, coins, "upper", strict = 1), "6.25% of all values are above 3.")
  expect_identical(say("binom", c(1, 3), coins, "bounded", strict = c(0, 0)), "87.5% of all values are at least 1 and at most 3.")
  expect_identical(say("binom", c(2, 2), coins, "bounded", strict = c(0, 0)), "37.5% of all values are exactly 2.")
  expect_identical(say("binom", c(1, 3), coins, "bounded", strict = c(1, 0)), "62.5% of all values are above 1 and at most 3.")
  expect_identical(say("binom", c(1, 3), coins, "tails", strict = c(1, 0)), "37.5% of all values are below 1 or at least 3.")

  # The ends of the scale.
  expect_identical(say("binom", 4, coins), "All values are at most 4.")
  expect_identical(say("binom", c(2, 2), coins, "tails", strict = c(0, 0)), "All values are at most 2 or at least 2.")
  expect_identical(say("binom", 4, coins, "upper", strict = 1), "No values are above 4.")
  expect_identical(say("norm", 9, normal), "More than 99.9% of all values are at most 9.")
  expect_identical(say("norm", 9, normal, "upper"), "Less than 0.01% of all values are at least 9.")
})

# Code ------------------------------------------------------------------------

test_that("the code the app shows gives the numbers the app shows", {
  app <- load_app()
  old <- options(visualize.engine = "none")
  on.exit(options(old))

  for (dist in names(visualize.distributions)) for (section in c("lower", "bounded", "upper", "tails")) {
    entry <- visualize.distributions[[dist]]
    stat <- entry$quantile(if (section %in% c("bounded", "tails")) c(.2, .8) else .7, entry$defaults)
    x <- suppressMessages(visualize.it(dist, stat, entry$defaults, section, strict = c(1, 0)))
    code <- app$explore_code(dist, x)
    expect_match(code, paste0("visualize.", dist, "("), fixed = TRUE)
    again <- suppressMessages(eval(parse(text = code), new.env()))
    expect_equal(again[c("probability", "strict", "section")], x[c("probability", "strict", "section")], info = code)
  }
})

test_that("the code reads the way people write it", {
  app <- load_app()
  x <- visualize.norm(1.96, engine = "none")
  expect_identical(app$explore_code("norm", x),
                   "library(visualize)\n\nvisualize.norm(stat = 1.96, mu = 0, sd = 1, section = \"lower\")")

  x <- visualize.binom(c(1, 3), 100000, 0.1 * 3, "bounded", strict = c(TRUE, FALSE), engine = "none")
  expect_match(app$explore_code("binom", x), "stat = c(1, 3), size = 100000, prob = 0.3, ", fixed = TRUE)
  expect_match(app$explore_code("binom", x), "strict = c(TRUE, FALSE))", fixed = TRUE)
  x <- visualize.binom(1, strict = TRUE, engine = "none")
  expect_match(app$explore_code("binom", x), "strict = TRUE)", fixed = TRUE)
  x <- visualize.binom(1, engine = "none")
  expect_no_match(app$explore_code("binom", x), "strict")
})

test_that("the code for a comparison gives the same table", {
  app <- load_app()
  old <- options(visualize.engine = "none")
  on.exit(options(old))
  shown <- list(distribution("binom", size = 20, prob = .5), distribution("norm", mu = 10, sd = 2.236))

  x <- visualize.compare(shown[[1]], shown[[2]], stat = 12, strict = TRUE)
  code <- app$compare_code(shown, x)
  expect_identical(code, paste(
    "library(visualize)", "", "visualize.compare(", "  distribution(\"binom\", size = 20, prob = 0.5),",
    "  distribution(\"norm\", mu = 10, sd = 2.236),", "  stat = 12, section = \"lower\", strict = TRUE", ")", sep = "\n"
  ))
  expect_equal(eval(parse(text = code), new.env())$summary, x$summary)

  # Without a region, and with colors that differ from the usual order.
  x <- visualize.compare(shown[[1]], shown[[2]])
  code <- app$compare_code(shown, x, colors = c("#FF5F05", "#0090A8"))
  expect_match(code, "colors = c(\"#FF5F05\", \"#0090A8\")", fixed = TRUE)
  expect_no_match(code, "stat")
  expect_equal(eval(parse(text = code), new.env())$plot$colors, c("#FF5F05", "#0090A8"))
})

# Controls --------------------------------------------------------------------

test_that("every parameter has a control with values the package accepts", {
  controls <- load_app()$controls
  expect_setequal(names(controls), names(visualize.distributions))

  for (dist in names(controls)) {
    entry <- visualize.distributions[[dist]]
    expect_identical(names(controls[[dist]]), names(entry$defaults), info = dist)
    highest <- lapply(controls[[dist]], `[[`, "max")

    for (name in names(controls[[dist]])) {
      control <- controls[[dist]][[name]]
      default <- entry$defaults[[name]]
      steps <- (default - control$min) / control$step
      expect_true(default >= control$min && default <= control$max, info = paste(dist, name))
      expect_equal(steps, round(steps), info = paste(dist, name))

      # Both ends work, at least while the other parameters leave room.
      if (dist == "unif") next
      for (end in c("min", "max")) {
        expect_no_error(entry$init(replace(highest, name, control[[end]])))
      }
    }
  }
})

test_that("sliders cover the graph in round steps", {
  app <- load_app()
  expect_equal(app$axis_limits("norm", list(mu = 0, sd = 1)), list(min = -3.3, max = 3.3, step = 0.01))
  expect_equal(app$axis_limits("binom", list(size = 12, prob = .5))[c("min", "max", "step")], list(min = 0, max = 12, step = 1))

  for (dist in names(visualize.distributions)) {
    entry <- visualize.distributions[[dist]]
    limits <- app$axis_limits(dist, entry$defaults)
    cutoffs <- app$start_cutoffs(dist)
    expect_true(limits$min <= cutoffs$low && cutoffs$low < cutoffs$high && cutoffs$high <= limits$max, info = dist)
    steps <- (c(cutoffs$low, cutoffs$high) - limits$min) / limits$step
    expect_equal(steps, round(steps), info = dist)
    # Something is shaded, and something is not.
    p <- visualize.it(dist, unlist(cutoffs[c("low", "high")]), entry$defaults, "bounded", strict = 0, engine = "none")$probability
    expect_true(p > 0.4 && p < 0.95, info = paste(dist, p))
  }
})
