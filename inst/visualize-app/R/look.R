# Colors and pieces that both tabs share.

illini_blue <- "#13294B"
illini_orange <- "#FF5F05"

# Graphs do not follow the page on their own, so they get the colors of the
# card they lie on. The dark colors were picked for that surface, not derived
# from the light ones.
palettes <- list(
  light = list(
    paper = "#FFFFFF", ink = "#1F2937", fill = illini_blue, outline = illini_orange,
    series = c("#1D58A7", "#FF5F05", "#0090A8", "#BF8000", "#A0286A", "#3C8D2F")
  ),
  dark = list(
    paper = "#191D24", ink = "#E5E7EB", fill = "#2F6DB5", outline = "#FF7A2E",
    series = c("#4A90E2", "#F06414", "#1AA5B8", "#C08A00", "#CC5C9B", "#4FA33F")
  )
)

draw <- function(x, colors, slots = NULL) {
  if (inherits(x, "visualize")) {
    x$plot[c("fill", "outline")] <- colors[c("fill", "outline")]
  } else {
    x$plot$colors <- colors$series[slots]
  }
  old <- par(bg = colors$paper, fg = colors$ink, col.axis = colors$ink, col.lab = colors$ink,
             col.main = colors$ink, col.sub = colors$ink, mar = c(5.4, 4.4, 3.8, 1.2))
  on.exit(par(old))
  plot(x, engine = "base")
}

# Next to the results, and below them on a phone.
controls_bar <- function(...) sidebar(width = 320, open = list(desktop = "open", mobile = "always"), ...)

plot_card <- function(id, click) {
  card(
    class = "plot-card", full_screen = TRUE, min_height = 400,
    card_body(class = "p-2", plotOutput(id, height = "100%", click = click))
  )
}

code_card <- function(id) {
  card(
    class = "code-card", fill = FALSE,
    card_header(
      class = "d-flex justify-content-between align-items-center", "R code",
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-copy` = id, "Copy")
    ),
    verbatimTextOutput(id, placeholder = TRUE)
  )
}

# Answers that stay on the page. An error from the package becomes a message
# in place of the graph, and leaves the other outputs empty.
answer <- function(code) tryCatch(suppressMessages(code), error = identity)
is_answer <- function(x) !inherits(x, "error")
