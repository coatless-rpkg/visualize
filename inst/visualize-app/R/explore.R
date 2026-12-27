# The first tab: one distribution, one region.

explore_start <- list(dist = "norm", params = list(mu = 0, sd = 1))

explore_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    fillable = TRUE,
    sidebar = controls_bar(picker_ui(ns("distribution"), explore_start$dist), region_ui(ns("region"))),
    layout_columns(
      fill = FALSE, col_widths = breakpoints(xs = c(12, 6, 6), lg = c(6, 3, 3)),
      value_box(
        textOutput(ns("region_text"), inline = TRUE), textOutput(ns("value"), inline = TRUE),
        textOutput(ns("words"), inline = TRUE)
      ),
      value_box("Mean (μ)", textOutput(ns("mean"), inline = TRUE)),
      value_box("Variance (σ²)", textOutput(ns("variance"), inline = TRUE))
    ),
    plot_card(ns("plot"), click = ns("click")),
    code_card(ns("code"))
  )
}

explore_server <- function(id, colors) {
  moduleServer(id, function(input, output, session) {
    picker <- picker_server("distribution", explore_start)
    choice <- picker$choice
    limits <- reactive({
      limits <- answer(axis_limits(choice()$dist, choice()$params))
      if (is_answer(limits)) limits
    })

    # Each distribution has cutoffs of its own. The region is the last one that
    # was looked at.
    start <- reactive({
      last <- isolate(region$region()$section)
      region_start(picker$dist(), if (is.null(last)) "lower" else last, start_cutoffs(picker$dist()))
    })
    discrete <- reactive(distributions[[picker$dist()]]$type == "discrete")
    region <- region_server("region", start, limits, discrete)
    observeEvent(input$click, region$move(input$click$x))

    result <- reactive({
      now <- region$region()
      answer(visualize.it(choice()$dist, now$stat, choice()$params, now$section, now$strict, engine = "none"))
    })
    shown <- reactive({
      req(is_answer(result()))
      result()
    })

    output$region_text <- renderText(region_text(shown()))
    output$value <- renderText(value_text(shown()))
    output$words <- renderText(in_words(shown()))
    output$mean <- renderText(moments_text(shown())[["mean"]])
    output$variance <- renderText(moments_text(shown())[["variance"]])
    output$code <- renderText(explore_code(choice()$dist, shown()))
    output$plot <- renderPlot({
      if (!is_answer(result())) validate(conditionMessage(result()))
      draw(result(), colors())
    }, res = 96, alt = reactive(if (is_answer(result())) alt_text(result()) else "No graph"))
  })
}
