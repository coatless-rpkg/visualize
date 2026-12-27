# The app behind visualize.app(). It computes nothing on its own: every number
# and graph comes from the package. Files in R/ are loaded first.

library(shiny)
library(bslib)
library(visualize)

ui <- page_navbar(
  title = tagList(tags$img(src = "icon.svg", alt = "", width = 32, height = 32), "visualize"),
  window_title = "visualize: explore probability distributions",
  id = "tab",
  fillable = TRUE,
  theme = bs_theme(
    preset = "shiny", primary = illini_blue, secondary = "#5B6472",
    "link-color" = "#1D58A7", "border-radius" = "0.5rem"
  ),
  header = tags$head(
    tags$link(rel = "icon", type = "image/svg+xml", href = "icon.svg"),
    tags$link(rel = "stylesheet", href = "app.css"),
    tags$style(HTML(slot_styles())),
    tags$script(src = "app.js")
  ),
  nav_panel("Explore", explore_ui("explore")),
  nav_panel("Compare", compare_ui("compare")),
  nav_spacer(),
  nav_item(tags$a(class = "nav-link", href = "https://r-pkg.thecoatlessprofessor.com/visualize/", target = "_blank", "Documentation")),
  nav_item(tags$a(class = "nav-link", href = "https://github.com/coatless-rpkg/visualize", target = "_blank", "GitHub")),
  nav_item(input_dark_mode(id = "dark_mode"))
)

server <- function(input, output, session) {
  colors <- reactive(palettes[[if (identical(input$dark_mode, "dark")) "dark" else "light"]])
  explore_server("explore", colors)
  compare_server("compare", colors)
}

shinyApp(ui, server)
