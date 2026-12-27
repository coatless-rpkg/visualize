# Reads a finished base graph, so that tests can compare what somebody sees
# with what the graph should show.

# The recorded calls to some of the functions of base graphics. The arguments
# start at place 2. The package records a graph as a single step, which would
# hide them.
drawn <- function(code, funs) {
  local_mocked_bindings(on_every_size = function(draw, x) draw(x))
  on_strict_pdf({
    grDevices::dev.control("enable")
    force(code)
    calls <- lapply(grDevices::recordPlot()[[1]], function(call) as.list(call[[2]]))
  })
  Filter(function(call) fun_of(call) %in% funs, calls)
}

fun_of <- function(call) call[[1]]$name

# The text around a graph, by its place.
graph_text <- function(code) {
  out <- list()
  for (call in drawn(code, c("C_title", "C_mtext"))) {
    if (fun_of(call) == "C_mtext") {
      place <- if (call[[3]] == 3) "above" else if (call[[4]] < 3.5) "letter" else "below"
      out[[place]] <- call[[2]][[1]]
    } else {
      if (!is.null(call[[2]])) out$title <- call[[2]][[1]]
      if (!is.null(call[[5]])) out$side <- call[[5]]
    }
  }
  out
}

# The color of every piece of text, by the kind of text.
text_colours <- function(code) {
  colour <- function(call) switch(fun_of(call),
    C_title = if (is.null(call[[2]])) c(lab = call$col.lab) else c(main = call$col.main),
    C_axis = if (!identical(call[[4]], FALSE)) c(axis = call$col.axis),
    C_mtext = c(line = call[[10]]),
    C_text = c(legend = call[[9]])
  )
  unlist(lapply(drawn(code, c("C_title", "C_mtext", "C_axis", "C_text")), colour))
}

# The labels of the x axis, and which of them are bold.
axis_text <- function(code) {
  calls <- Filter(function(call) call[[2]] == 1 && !is.logical(call[[4]]), drawn(code, "C_axis"))
  labels <- lapply(calls, `[[`, 4)
  data.frame(
    at = vapply(calls, `[[`, 0, 3),
    label = vapply(labels, function(label) if (is.expression(label)) label[[1]][[2]] else label, ""),
    bold = vapply(labels, is.expression, NA)
  )
}

# The lines through the plot, such as curves and outlines.
lines_of <- function(code) {
  calls <- Filter(function(call) call[[3]] == "l", drawn(code, "C_plotXY"))
  lapply(calls, function(call) list(x = call[[2]]$x, y = call[[2]]$y, type = call[[5]], colour = call[[6]]))
}

# Filled areas and bars.
areas_of <- function(code) {
  calls <- Filter(function(call) max(call[[3]]) > 0, drawn(code, "C_polygon"))
  lapply(calls, function(call) list(x = call[[2]], y = call[[3]], fill = call[[4]]))
}
bars_of <- function(code) {
  lapply(drawn(code, "C_rect"), function(call) {
    list(left = call[[2]], right = call[[4]], height = call[[5]], fill = call[[6]], outline = call[[7]])
  })
}

# The marks below the axis.
number_line <- function(code) {
  calls <- Filter(function(call) max(call[[3]]) < 0, drawn(code, c("C_segments", "C_symbols", "C_polygon")))
  rows <- function(fun, row) do.call(rbind, lapply(Filter(function(call) fun_of(call) == fun, calls), row))
  list(
    lines = rows("C_segments", function(call) data.frame(from = call[[2]], to = call[[4]], colour = call[[6]])),
    dots = rows("C_symbols", function(call) data.frame(x = call[[2]], solid = !is.na(call[[7]]), colour = call[[8]])),
    arrows = rows("C_polygon", function(call) data.frame(tip = call[[2]][1], tail = call[[2]][2], colour = call[[4]]))
  )
}

# The entries of a legend, from top to bottom: their labels, and the color,
# line type and symbol that stand next to them.
legend_of <- function(code) {
  calls <- drawn(code, c("C_text", "C_segments", "C_plotXY"))
  text <- Filter(function(call) fun_of(call) == "C_text", calls)[[1]]
  out <- data.frame(y = text[[2]]$y, colour = NA_character_, type = NA_real_, square = FALSE)
  out$label <- as.list(text[[3]])
  row <- function(y) match(round(y, 9), round(out$y, 9))
  for (call in calls) {
    if (fun_of(call) == "C_segments" && min(call[[3]]) > 0) {
      out[row(call[[3]]), c("colour", "type")] <- list(call[[6]], call[[7]])
    } else if (fun_of(call) == "C_plotXY" && call[[3]] == "p") {
      out[row(call[[2]]$y), c("colour", "square")] <- list(call[[6]], call[[4]] == 15)
    }
  }
  out
}

# "#1D58A7" for any strength of that color, and that strength.
solid <- function(colour) grDevices::rgb(t(grDevices::col2rgb(colour)), maxColorValue = 255)
strength <- function(colour) unname(grDevices::col2rgb(colour, alpha = TRUE)["alpha", ] / 255)
