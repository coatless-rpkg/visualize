# A module to pick a distribution and to set its parameters.

# "Normal" for norm, sorted into continuous and discrete distributions.
family_name <- function(dist) sub(" distribution$", "", distributions[[dist]]$name)

dist_choices <- function() {
  dists <- names(distributions)
  names(dists) <- vapply(dists, family_name, "")
  dists <- dists[order(names(dists))]
  type <- vapply(dists, function(dist) distributions[[dist]]$type, "")
  list(Continuous = as.list(dists[type == "continuous"]), Discrete = as.list(dists[type == "discrete"]))
}

picker_ui <- function(id, dist, label = "Distribution") {
  ns <- NS(id)
  tagList(
    selectInput(ns("dist"), label, dist_choices(), selected = dist, selectize = FALSE, width = "100%"),
    uiOutput(ns("params"))
  )
}

# `start` is a list with the name of a distribution as `dist` and its
# parameters as `params`. Returns the name as the reactive `dist`, and both as
# the reactive value `choice`.
picker_server <- function(id, start) {
  moduleServer(id, function(input, output, session) {
    box <- function(dist, name) paste(dist, name, sep = "_")

    # What a number box holds, or will hold once it is on the page. Boxes keep
    # their values while another distribution is shown.
    value_of <- function(dist, name) {
      value <- input[[box(dist, name)]]
      if (!is.null(value)) return(as.numeric(value))
      if (dist == start$dist) start$params[[name]] else distributions[[dist]]$defaults[[name]]
    }
    params_of <- function(dist) sapply(names(controls[[dist]]), function(name) value_of(dist, name), simplify = FALSE)

    chosen <- reactive(if (is.null(input$dist)) start$dist else input$dist)

    output$params <- renderUI({
      dist <- chosen()
      lapply(names(controls[[dist]]), function(name) {
        control <- controls[[dist]][[name]]
        number_slider(session$ns(box(dist, name)), control$label, isolate(value_of(dist, name)),
                      control$min, control$max, control$step, grows = !control$all)
      })
    })

    # A reactive value stays quiet when the page only reports what is known.
    choice <- reactiveVal(start)
    observe(choice(list(dist = chosen(), params = params_of(chosen()))), priority = 10)
    list(dist = chosen, choice = choice)
  })
}
