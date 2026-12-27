# A module to choose the region of a graph and its cutoffs.

# Sliders and round numbers ---------------------------------------------------

# The largest of 1, 2, 5, 10, 20, ... that is not above `size`.
round_step <- function(size) {
  power <- 10^floor(log10(size))
  max(Filter(function(step) step * power <= size, c(1, 2, 5))) * power
}

round_to <- function(x, step) round(round(x / step) * step, 10)

# The part of the axis that the sliders cover.
axis_limits <- function(dist, params) {
  entry <- distributions[[dist]]
  x <- range(visualize.it(dist, entry$quantile(0.5, params), params, "lower", engine = "none")$data$x)
  step <- if (entry$type == "discrete") 1 else round_step(diff(x) / 500)
  list(min = round(floor(x[1] / step) * step, 10), max = round(ceiling(x[2] / step) * step, 10), step = step)
}

# Round cutoffs to begin with. For the standard normal distribution they are
# -1 and 1.
start_cutoffs <- function(dist) {
  entry <- distributions[[dist]]
  if (entry$type == "discrete") {
    q <- entry$quantile(c(.25, .75), entry$defaults)
  } else {
    limits <- axis_limits(dist, entry$defaults)
    q <- round_to(entry$quantile(c(.16, .84), entry$defaults), round_step((limits$max - limits$min) / 20))
  }
  list(one = q[2], low = q[1], high = q[2])
}

# The cutoff that a click at `x` moves. An empty one is filled first.
nearest_cutoff <- function(now, x, step) {
  nearest <- which.min(replace(abs(now - x), is.na(now), -1))
  stats::setNames(round_to(x, step), names(now)[nearest])
}

# Page ------------------------------------------------------------------------

sections <- c("Lower tail" = "lower", "Between" = "bounded", "Upper tail" = "upper", "Both tails" = "tails")

# A small bell curve with the region filled in.
region_icon <- function(section) {
  curve <- function(from, to) {
    x <- seq(from, to, length.out = 25)
    paste(sprintf("%.1f,%.1f", 24 + 7.5 * x, 19 - 16 * exp(-x^2 / 2)), collapse = " ")
  }
  area <- function(from, to) {
    tags$polygon(points = sprintf("%.1f,19 %s %.1f,19", 24 + 7.5 * from, curve(from, to), 24 + 7.5 * to))
  }
  tag("svg", list(
    viewBox = "0 0 48 22", class = "region-icon", `aria-hidden` = "true",
    switch(section,
      lower = area(-3, 0.7),
      upper = area(0.7, 3),
      bounded = area(-1, 1),
      tails = list(area(-3, -1), area(1, 3))
    ),
    tags$polyline(points = curve(-3, 3))
  ))
}

region_ui <- function(id) div(class = "cutoffs", uiOutput(NS(id, "controls")))

# `name_of` turns the name of a control into its id, and `now` holds the values.
region_controls <- function(ns, name_of, now, limits, discrete) {
  number <- function(name, label) {
    number_slider(ns(name_of(name)), label, now[[name]], limits$min, limits$max, limits$step)
  }
  include <- function(name, label) {
    if (discrete) input_switch(ns(name_of(name)), label, now[[name]])
  }
  when <- function(sections, ...) {
    one_of <- paste0("['", paste(sections, collapse = "', '"), "'].includes(input.", name_of("section"), ")")
    conditionalPanel(one_of, ns = ns, ...)
  }
  tagList(
    div(
      class = "region-choice mb-3",
      radioButtons(ns(name_of("section")), "Region", selected = now$section, choiceValues = unname(sections),
                   choiceNames = lapply(names(sections), function(name) tagList(region_icon(sections[[name]]), name)))
    ),
    when(
      c("lower", "upper"),
      number("one", "Cutoff"), include("include_one", "Include the cutoff")
    ),
    when(
      c("bounded", "tails"),
      number("low", "Lower cutoff"), include("include_low", "Include the lower cutoff"),
      number("high", "Upper cutoff"), include("include_high", "Include the upper cutoff")
    ),
    p(class = "hint", "You can also click on the graph to move a cutoff."),
    if (!discrete) p(class = "hint", "On a curve, a single value has no probability. So < and ≤ give the same result.")
  )
}

# Server ----------------------------------------------------------------------

# What a set of controls holds at first. A new `key` gives new controls, so a
# late report about old ones cannot change them.
region_start <- function(key, section, cutoffs) {
  c(list(key = key, section = section, include_one = TRUE, include_low = TRUE, include_high = TRUE), cutoffs)
}

# `start`, `limits` and `discrete` are reactive. `limits` may be NULL, while a
# parameter is wrong. Returns the region as a reactive value and a function
# that moves the nearest cutoff.
region_server <- function(id, start, limits, discrete) {
  moduleServer(id, function(input, output, session) {
    name_of <- function(name) paste(name, start()$key, sep = "_")

    # What a control holds, or will hold once it is on the page.
    value_of <- function(name) {
      value <- input[[name_of(name)]]
      if (is.null(value)) start()[[name]] else value
    }

    output$controls <- renderUI({
      start()
      now <- isolate(sapply(setdiff(names(start()), "key"), value_of, simplify = FALSE))
      range <- isolate(limits())
      if (is.null(range)) range <- list(min = now$low, max = now$high, step = 1)
      region_controls(session$ns, name_of, now, range, discrete())
    })
    observe({
      req(limits())
      session$sendCustomMessage("slider-range", c(list(ids = session$ns(name_of(c("one", "low", "high")))), limits()))
    })

    active <- reactive(if (value_of("section") %in% c("bounded", "tails")) c("low", "high") else "one")
    cutoffs <- reactive(vapply(active(), function(name) as.numeric(value_of(name)), 0))

    # A reactive value stays quiet when the page only reports what is known.
    region <- reactiveVal()
    observe({
      include <- vapply(paste0("include_", active()), function(name) isTRUE(value_of(name)), NA)
      region(list(stat = unname(cutoffs()), section = value_of("section"), strict = unname(discrete() & !include)))
    }, priority = 5)

    move <- function(x) {
      req(limits())
      to <- nearest_cutoff(cutoffs(), x, limits()$step)
      updateNumericInput(session, name_of(names(to)), value = to[[1]])
    }

    list(region = region, move = move)
  })
}
