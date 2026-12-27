# What a browser sends when the app opens. Each distribution has controls of
# its own, so their names end in the name of the distribution.
start_explore <- function(session) {
  session$setInputs(
    dark_mode = "light",
    `explore-distribution-dist` = "norm",
    `explore-region-section_norm` = "lower",
    `explore-region-one_norm` = 1, `explore-region-low_norm` = -1, `explore-region-high_norm` = 1
  )
}

test_that("Explore opens with the standard normal distribution", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_explore(session)
    expect_identical(output$`explore-region_text`, "P(Z ≤ 1)")
    expect_identical(output$`explore-value`, "0.841")
    expect_identical(output$`explore-words`, "84.1% of all values are at most 1.")
    expect_identical(output$`explore-mean`, "0")
    expect_identical(output$`explore-variance`, "1")
    expect_match(output$`explore-code`, "visualize.norm(stat = 1, mu = 0, sd = 1, section = \"lower\")", fixed = TRUE)
    expect_match(output$`explore-plot`$src, "^data:image/png")
    expect_identical(output$`explore-plot`$alt, "Normal distribution, mu = 0, sd = 1. P(Z ≤ 1) = 0.841. mean = 0, variance = 1.")
  })
})

test_that("Explore follows the region, the cutoffs and the parameters", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_explore(session)
    session$setInputs(`explore-region-one_norm` = 1.96)
    expect_identical(output$`explore-value`, "0.975")
    session$setInputs(`explore-region-section_norm` = "tails", `explore-region-low_norm` = -1.96, `explore-region-high_norm` = 1.96)
    expect_identical(output$`explore-value`, "0.05")
    session$setInputs(`explore-region-section_norm` = "bounded")
    expect_identical(output$`explore-value`, "0.95")

    session$setInputs(`explore-distribution-norm_mu` = 100, `explore-distribution-norm_sd` = 15)
    expect_identical(output$`explore-mean`, "100")
    expect_identical(output$`explore-variance`, "225")
    # The statistic stays where it was put.
    expect_match(output$`explore-code`, "stat = c(-1.96, 1.96), mu = 100, sd = 15", fixed = TRUE)
  })
})

test_that("another distribution starts with fitting numbers, before the page reports any", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_explore(session)
    session$setInputs(`explore-distribution-dist` = "binom")
    expect_match(output$`explore-code`, "visualize.binom(stat = 2, size = 3, prob = 0.5, section = \"lower\")", fixed = TRUE)

    # The region stays the one that was chosen.
    session$setInputs(`explore-region-section_binom` = "bounded")
    expect_identical(output$`explore-region_text`, "P(1 ≤ X ≤ 2)")
    session$setInputs(`explore-distribution-dist` = "exp")
    expect_identical(output$`explore-region_text`, "P(0.2 ≤ X ≤ 1.8)")
  })
})

test_that("each distribution keeps what was asked of it", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_explore(session)
    session$setInputs(`explore-region-one_norm` = 1.96, `explore-distribution-norm_mu` = 0, `explore-distribution-norm_sd` = 2)
    session$setInputs(`explore-distribution-dist` = "binom", `explore-region-section_binom` = "upper")

    # A late report about the normal distribution changes nothing here.
    now <- output$`explore-code`
    session$setInputs(`explore-region-one_norm` = 1.97)
    expect_identical(output$`explore-code`, now)

    session$setInputs(`explore-distribution-dist` = "norm")
    expect_match(output$`explore-code`, "visualize.norm(stat = 1.97, mu = 0, sd = 2, section = \"lower\")", fixed = TRUE)
  })
})

test_that("a graph is drawn once per change", {
  skip_without_app()
  drawn <- 0
  original <- draw_base
  local_mocked_bindings(draw_base = function(x) {
    drawn <<- drawn + 1
    original(x)
  })
  shiny::testServer(visualize.app(), {
    start_explore(session)
    output$`explore-plot`
    expect_identical(drawn, 1)
    session$setInputs(`explore-distribution-dist` = "binom")
    output$`explore-plot`
    expect_identical(drawn, 2)

    # The page reports the numbers that R put into its new boxes. Whole numbers
    # arrive as integers.
    session$setInputs(
      `explore-distribution-binom_size` = 3L, `explore-distribution-binom_prob` = 0.5, `explore-region-section_binom` = "lower",
      `explore-region-one_binom` = 2L, `explore-region-low_binom` = 1L, `explore-region-high_binom` = 2L
    )
    output$`explore-plot`
    expect_identical(drawn, 2)
  })
})

test_that("only discrete distributions can leave the cutoff out", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_explore(session)
    controls <- function() as.character(output$`explore-region-controls`$html)
    expect_no_match(controls(), "Include the cutoff")
    session$setInputs(`explore-distribution-dist` = "pois", `explore-region-include_one_pois` = FALSE)
    expect_match(controls(), "Include the cutoff")
    expect_match(output$`explore-region_text`, "P(X < ", fixed = TRUE)
    session$setInputs(`explore-region-section_pois` = "bounded", `explore-region-include_low_pois` = FALSE)
    expect_match(output$`explore-code`, "strict = c(TRUE, FALSE)", fixed = TRUE)
  })
})

test_that("a click on the graph moves the nearest cutoff", {
  nearest <- load_app()$nearest_cutoff
  expect_equal(nearest(c(one = 1), 0.50321, step = 0.01), c(one = 0.5))
  expect_equal(nearest(c(low = -1, high = 1), -2.0018, step = 0.01), c(low = -2))
  expect_equal(nearest(c(low = -1, high = 1), 1.4996, step = 0.01), c(high = 1.5))
  expect_equal(nearest(c(low = 2, high = 5), 3.7, step = 1), c(high = 4))
  # An empty box is filled first.
  expect_equal(nearest(c(low = -1, high = NA), -1.2, step = 0.1), c(high = -1.2))
})

test_that("clicks on the graph reach the number boxes", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    moved <- note_moves(session)
    start_explore(session)
    session$setInputs(`explore-click` = list(x = 0.50321))
    expect_identical(moved(), list(one_norm = "0.5"))
    session$setInputs(`explore-region-section_norm` = "bounded", `explore-click` = list(x = -2.0018))
    expect_identical(moved(), list(one_norm = "0.5", low_norm = "-2"))
  })
})

test_that("a graph has the colors of the page it lies on", {
  skip_without_app()
  palettes <- load_app()$palettes
  seen <- NULL
  original <- draw_base
  local_mocked_bindings(draw_base = function(x) {
    seen <<- c(list(paper = solid(graphics::par("bg")), ink = graphics::par("fg")), x$plot[c("fill", "outline")])
    original(x)
  })
  shiny::testServer(visualize.app(), {
    start_explore(session)
    for (mode in c("light", "dark")) {
      session$setInputs(dark_mode = mode)
      output$`explore-plot`
      expect_equal(seen, palettes[[mode]][c("paper", "ink", "fill", "outline")])
    }
  })
})

test_that("a wrong or missing number shows a message instead of a graph", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_explore(session)
    session$setInputs(`explore-distribution-norm_mu` = 0, `explore-distribution-norm_sd` = 0)
    expect_error(output$`explore-plot`, "`sd` must be greater than 0", fixed = TRUE)
    expect_error(output$`explore-code`, class = "shiny.silent.error")
    session$setInputs(`explore-distribution-norm_sd` = NA)
    expect_error(output$`explore-plot`, "`sd` must be a single finite number", fixed = TRUE)

    # The controls survive a detour, so that the number can be corrected.
    session$setInputs(`explore-distribution-dist` = "exp")
    session$setInputs(`explore-distribution-dist` = "norm")
    expect_match(as.character(output$`explore-region-controls`$html), "Cutoff")

    session$setInputs(`explore-distribution-norm_sd` = 1, `explore-region-one_norm` = NA)
    expect_error(output$`explore-plot`, "`stat` must be a number", fixed = TRUE)
    session$setInputs(`explore-region-one_norm` = 1)
    expect_identical(output$`explore-value`, "0.841")
  })
})
