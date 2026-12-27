# The second tab: up to six distributions on one graph.

# Comparisons that show something, to start from.
one <- function(dist, ...) list(dist = dist, params = list(...))
examples <- list(
  "Binomial and normal" = list(
    shown = list(one("binom", size = 20, prob = 0.5), one("norm", mu = 10, sd = 2.236)),
    section = "lower", cutoffs = list(one = 12, low = 8, high = 12)
  ),
  "Student's t and normal" = list(
    shown = list(one("t", df = 1), one("t", df = 5), one("norm", mu = 0, sd = 1)),
    section = "upper", cutoffs = list(one = 2, low = -2, high = 2)
  ),
  "Rare events: binomial and Poisson" = list(
    shown = list(one("binom", size = 60, prob = 0.05), one("pois", lambda = 3)),
    section = "lower", cutoffs = list(one = 3, low = 2, high = 4)
  ),
  "Same mean, different spread" = list(
    shown = list(one("norm", mu = 0, sd = 0.5), one("norm", mu = 0, sd = 1), one("norm", mu = 0, sd = 2)),
    section = "bounded", cutoffs = list(one = 1, low = -1, high = 1)
  ),
  "Waiting for one, two or three events" = list(
    shown = list(one("gamma", alpha = 1, theta = 1), one("gamma", alpha = 2, theta = 1), one("gamma", alpha = 3, theta = 1)),
    section = "upper", cutoffs = list(one = 3, low = 1, high = 3)
  )
)

# Page ------------------------------------------------------------------------

compare_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    fillable = TRUE,
    sidebar = controls_bar(
      selectInput(ns("example"), "Start from an example", names(examples), selectize = FALSE, width = "100%"),
      div(id = ns("rows"), class = "rows"),
      actionButton(ns("add"), "Add a distribution", class = "btn-sm btn-outline-secondary"),
      input_switch(ns("ask"), "Compare a probability", TRUE),
      conditionalPanel("input.ask", ns = ns, region_ui(ns("region")))
    ),
    plot_card(ns("plot"), click = ns("click")),
    card(class = "table-card", fill = FALSE, uiOutput(ns("table"))),
    code_card(ns("code"))
  )
}

# One distribution of the comparison. `slot` is its place among the colors.
row_ui <- function(ns, id, dist, slot) {
  div(
    id = ns(id), class = paste0("row-card slot-", slot),
    actionButton(ns(paste0(id, "_remove")), "Remove", class = "btn-sm remove"),
    picker_ui(ns(id), dist)
  )
}

# The colors of the slots, for the page and for both modes.
slot_styles <- function() {
  rule <- function(mode, colors) {
    paste0(mode, " .slot-", seq_along(colors), " { --slot: ", colors, "; }", collapse = "\n")
  }
  paste(rule("", palettes$light$series), rule("[data-bs-theme=\"dark\"]", palettes$dark$series), sep = "\n")
}

summary_table <- function(x, shown, slots) {
  header <- c("", "Distribution", "Parameters", "Mean (μ)", "Variance (σ²)", if (!is.null(x$stat)) typeset(x$plot$labels$region$text))
  rows <- Map(function(i, one, slot) {
    moments <- moments_text(visualize.it(one$dist, 0, one$params, "lower", engine = "none"))
    kind <- distributions[[one$dist]]$type
    tags$tr(
      tags$td(tags$span(class = paste0("swatch ", kind, " slot-", slot))),
      tags$th(scope = "row", family_name(one$dist)),
      tags$td(x$summary$parameters[i]),
      tags$td(moments[["mean"]]),
      tags$td(moments[["variance"]]),
      if (!is.null(x$stat)) tags$td(class = "answer", value_label(sub(".*: P ", "", x$plot$labels$legend[[i]]$text)))
    )
  }, seq_along(shown), shown, slots)
  tags$table(
    class = "table mb-0",
    tags$thead(tags$tr(lapply(header, function(text) tags$th(scope = "col", text)))),
    tags$tbody(unname(rows))
  )
}

# Server ----------------------------------------------------------------------

compare_server <- function(id, colors) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # The distributions on the page. Each keeps its color for as long as it is
    # there, whatever happens to the others.
    rows <- reactiveVal(list())
    count <- 0
    add <- function(start) {
      count <<- count + 1
      id <- paste0("row", count)
      slot <- min(setdiff(seq_along(palettes$light$series), vapply(rows(), `[[`, 0, "slot")))
      insertUI(paste0("#", ns("rows")), "beforeEnd", row_ui(ns, id, start$dist, slot), immediate = TRUE)
      rows(c(rows(), list(list(id = id, slot = slot, choice = picker_server(id, start)$choice))))
      observeEvent(input[[paste0(id, "_remove")]], if (length(rows()) > 1) remove(id))
    }
    remove <- function(id) {
      removeUI(paste0("#", ns(id)), immediate = TRUE)
      rows(Filter(function(row) row$id != id, rows()))
    }

    # An example replaces everything, the region included.
    start <- reactiveVal()
    loaded <- 0
    observeEvent(input$example, {
      example <- examples[[input$example]]
      for (row in rows()) remove(row$id)
      for (one in example$shown) add(one)
      loaded <<- loaded + 1
      start(region_start(paste0("example", loaded), example$section, example$cutoffs))
    }, priority = 20)
    observeEvent(input$add, if (length(rows()) < length(palettes$light$series)) add(explore_start))
    observe(updateActionButton(session, "add", disabled = length(rows()) >= length(palettes$light$series)))

    shown <- reactive({
      req(length(rows()) > 0)
      lapply(rows(), function(row) row$choice())
    })
    slots <- reactive(vapply(rows(), `[[`, 0, "slot"))
    ask <- function(...) {
      made <- function(one) do.call(distribution, c(one$dist, one$params))
      answer(do.call(visualize.compare, c(lapply(shown(), made), list(...), engine = "none")))
    }

    types <- reactive(vapply(shown(), function(one) distributions[[one$dist]]$type, ""))
    limits <- reactive({
      x <- ask()
      if (!is_answer(x)) return(NULL)
      range <- range(unlist(lapply(x$curves, function(curve) range(curve$data$x))))
      # Bars call for whole numbers. Halves help to compare them to a curve.
      step <- if (all(types() == "discrete")) 1 else if (any(types() == "discrete")) 0.5 else round_step(diff(range) / 500)
      list(min = floor(range[1] / step) * step, max = ceiling(range[2] / step) * step, step = step)
    })
    region <- region_server("region", reactive(req(start())), limits, reactive(any(types() == "discrete")))
    observeEvent(input$click, if (isTRUE(input$ask)) region$move(input$click$x))

    result <- reactive({
      if (isTRUE(input$ask)) do.call(ask, req(region$region())) else ask()
    })
    answered <- reactive({
      req(is_answer(result()))
      result()
    })

    output$table <- renderUI(summary_table(answered(), shown(), slots()))
    output$code <- renderText({
      usual <- identical(as.integer(slots()), seq_along(slots()))
      compare_code(shown(), answered(), colors = if (!usual) palettes$light$series[slots()])
    })
    output$plot <- renderPlot({
      if (!is_answer(result())) validate(conditionMessage(result()))
      draw(result(), colors(), slots())
    }, res = 96, alt = reactive(if (is_answer(result())) alt_text(result()) else "No graph"))
  })
}
