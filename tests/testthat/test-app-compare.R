start_compare <- function(session, example = names(load_app()$examples)[1]) {
  session$setInputs(
    dark_mode = "light",
    `compare-example` = example, `compare-ask` = TRUE
  )
}

test_that("Compare opens with a binomial distribution and its normal approximation", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_compare(session)
    code <- output$`compare-code`
    expect_match(code, "distribution(\"binom\", size = 20, prob = 0.5)", fixed = TRUE)
    expect_match(code, "stat = 12, section = \"lower\"", fixed = TRUE)
    expect_no_match(code, "colors")

    table <- as.character(output$`compare-table`$html)
    rows <- strsplit(table, "<tr>", fixed = TRUE)[[1]][-1]
    expect_length(rows, 3)
    expect_match(rows[1], "P(X ≤ 12)", fixed = TRUE)
    expect_match(rows[2], "Binomial.*size = 20, prob = 0[.]5.*0[.]868")
    expect_match(rows[3], "Normal.*mu = 10, sd = 2[.]236.*0[.]814")
    expect_match(output$`compare-plot`$src, "^data:image/png")
    expect_match(output$`compare-plot`$alt, "Binomial and Normal distributions. P(X ≤ 12). Binomial, size = 20", fixed = TRUE)
  })
})

test_that("every example can be drawn, and its code runs", {
  skip_without_app()
  old <- options(visualize.engine = "none")
  on.exit(options(old))
  for (example in names(load_app()$examples)) {
    shiny::testServer(visualize.app(), {
      start_compare(session, example)
      expect_match(output$`compare-plot`$src, "^data:image/png")
      result <- eval(parse(text = output$`compare-code`), new.env())
      # The region tells the distributions apart.
      expect_true(all(result$summary$probability > 0.01 & result$summary$probability < 0.99), info = example)
    })
  }
})

test_that("distributions can be added, changed and removed", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_compare(session)
    session$setInputs(`compare-add` = 1)
    expect_match(output$`compare-code`, "distribution(\"norm\", mu = 0, sd = 1)", fixed = TRUE)
    session$setInputs(`compare-row3-dist` = "t", `compare-row3-t_df` = 7)
    expect_match(output$`compare-code`, "distribution(\"t\", df = 7)", fixed = TRUE)

    # The others keep their colors, and a new one gets the color that is free.
    session$setInputs(`compare-row1_remove` = 1)
    expect_no_match(output$`compare-code`, "binom")
    expect_match(output$`compare-code`, "colors = c(\"#FF5F05\", \"#0090A8\")", fixed = TRUE)
    session$setInputs(`compare-add` = 2)
    expect_match(output$`compare-code`, "colors = c(\"#FF5F05\", \"#0090A8\", \"#1D58A7\")", fixed = TRUE)
  })
})

test_that("the graph and the table agree on the colors, also after a change", {
  skip_without_app()
  palettes <- load_app()$palettes
  seen <- NULL
  original <- draw_base_comparison
  local_mocked_bindings(draw_base_comparison = function(x) {
    seen <<- list(paper = solid(graphics::par("bg")), ink = graphics::par("fg"), series = x$plot$colors)
    original(x)
  })
  shiny::testServer(visualize.app(), {
    start_compare(session, "Student's t and normal")
    session$setInputs(`compare-row1_remove` = 1)
    for (mode in c("light", "dark")) {
      session$setInputs(dark_mode = mode)
      output$`compare-plot`
      expected <- palettes[[mode]][c("paper", "ink", "series")]
      expected$series <- expected$series[2:3]
      expect_equal(seen, expected)
    }
    table <- as.character(output$`compare-table`$html)
    expect_equal(regmatches(table, gregexpr("slot-[0-9]", table))[[1]], c("slot-2", "slot-3"))
  })
})

test_that("clicks on the graph move a cutoff, as long as there is one", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    moved <- note_moves(session)
    start_compare(session)
    session$setInputs(`compare-click` = list(x = 9.8))
    expect_identical(moved(), list(one_example1 = "10"))
    session$setInputs(`compare-ask` = FALSE, `compare-click` = list(x = 5))
    expect_identical(moved(), list(one_example1 = "10"))
  })
})

test_that("Compare stops at six distributions and keeps the last one", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_compare(session)
    for (i in 1:7) session$setInputs(`compare-add` = i)
    expect_length(gregexpr("distribution(", output$`compare-code`, fixed = TRUE)[[1]], 6)
    for (i in 1:6) do.call(session$setInputs, stats::setNames(list(1), paste0("compare-row", i, "_remove")))
    expect_length(gregexpr("distribution(", output$`compare-code`, fixed = TRUE)[[1]], 1)
  })
})

test_that("the region is optional in Compare", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_compare(session)
    session$setInputs(`compare-ask` = FALSE)
    expect_no_match(output$`compare-code`, "stat")
    expect_no_match(as.character(output$`compare-table`$html), "P(", fixed = TRUE)
    expect_match(output$`compare-plot`$src, "^data:image/png")
  })
})

test_that("a wrong number in Compare shows a message", {
  skip_without_app()
  shiny::testServer(visualize.app(), {
    start_compare(session)
    session$setInputs(`compare-row1-dist` = "binom", `compare-row1-binom_prob` = 2)
    expect_error(output$`compare-plot`, "`prob` must be between 0 and 1", fixed = TRUE)
    session$setInputs(`compare-row1-binom_prob` = 0.5)
    expect_match(output$`compare-plot`$src, "^data:image/png")
  })
})

test_that("the app and the package draw in the same colors", {
  skip_without_app()
  light <- load_app()$palettes$light
  expect_equal(light$series, compare_colors)
  expect_equal(light[c("fill", "outline")], visualize.norm(1, engine = "none")$plot[c("fill", "outline")])
})

test_that("colors chosen for the session do not get in the way of the app", {
  skip_without_app()
  old <- options(visualize.colors = c("navy", "tomato"))
  on.exit(options(old))
  shiny::testServer(visualize.app(), {
    start_compare(session, "Student's t and normal")
    expect_match(output$`compare-plot`$src, "^data:image/png")
    expect_match(output$`compare-code`, "distribution(\"norm\", mu = 0, sd = 1)", fixed = TRUE)
  })
})
