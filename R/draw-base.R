# Draws a description with base graphics.

# Text sizes and the marks below the axis depend on the size of the plot. This
# draws now, and again whenever that size changes: when somebody resizes a
# window, and when RStudio, knitr or Shiny replay the plot.
on_every_size <- function(draw, x) {
  grDevices::recordGraphics(draw(x), list(draw = draw, x = x), topenv())
}

# Measurements ----------------------------------------------------------------

# User coordinate of a line in the bottom margin.
margin_y <- function(line) {
  usr <- graphics::par("usr")
  inches <- line * graphics::par("csi") * graphics::par("mex")
  usr[3] - inches * diff(usr[3:4]) / graphics::par("pin")[2]
}

# Inches in the units of the x axis.
inches_x <- function(inches) inches * diff(graphics::par("usr")[1:2]) / graphics::par("pin")[1]

# Room for text that is centered over the plot, in inches.
panel_width <- function() {
  graphics::par("pin")[1] + 2 * min(graphics::par("mai")[c(2, 4)]) - 0.1
}

# The largest size up to `cex` at which a label fits. Sizes are tried one by
# one, because on bitmap devices the width does not grow evenly with the size.
fit_cex <- function(label, cex) {
  label <- as.expression(label)
  smallest <- 0.3 * cex
  while (cex > smallest && graphics::strwidth(label, "inches", cex = cex) > panel_width()) cex <- 0.98 * cex
  cex
}

# Colors ----------------------------------------------------------------------

# Text takes the foreground color, unless par() holds a color for this part of
# it. So par(bg = "black", fg = "white") is enough for a dark background.
text_colour <- function(part) {
  colour <- graphics::par(paste0("col.", part))
  if (colour == "black") graphics::par("fg") else colour
}

# Mixes the foreground color into the background. Unlike transparency, this
# works on every device.
tint <- function(amount) {
  paper <- graphics::par("bg")
  if (is.na(paper) || paper == "transparent") paper <- "white"
  mixed <- grDevices::colorRamp(c(paper, graphics::par("fg")))(amount)
  grDevices::rgb(mixed, maxColorValue = 255)
}

# Pieces ----------------------------------------------------------------------

base_bars <- function(x) {
  d <- x$data
  # Bars too thin for an outline of their own stand together and share one.
  thin <- graphics::par("pin")[1] / diff(graphics::par("usr")[1:2]) < 0.1
  half <- if (thin) 0.5 else bar_half
  graphics::rect(d$x - half, 0, d$x + half, d$y, col = tint(0.12), border = NA)
  for (run in shaded_runs(d)) {
    run <- run[run$y > 0, ]
    if (nrow(run) == 0) next
    graphics::rect(run$x - half, 0, run$x + half, run$y, col = x$plot$fill, lwd = 2, ljoin = 1,
                   border = if (thin) NA else x$plot$outline)
    if (thin) graphics::lines(bar_steps(run), col = x$plot$outline, lwd = 2, lend = 1)
  }
}

base_curve <- function(x) {
  d <- capped_at(x$data, x$plot$height)
  runs <- shaded_runs(d)
  for (run in runs) {
    graphics::polygon(c(run$x[1], run$x, run$x[nrow(run)]), c(0, run$y, 0), col = x$plot$fill, border = NA)
  }
  graphics::lines(d$x, d$y, col = tint(0.55), lwd = 2)
  for (run in runs) graphics::lines(region_edge(run, x$stat), col = x$plot$outline, lwd = 3, lend = 1)
}

# The number line below the axis.
base_marks <- function(marks, colour) {
  old <- graphics::par(xpd = NA)
  on.exit(graphics::par(old))
  y <- margin_y(2.35)
  radius <- 0.055 * graphics::par("cex")
  edge <- graphics::par("usr")[1:2]

  for (i in seq_len(nrow(marks))) {
    m <- marks[i, ]
    # Open dots stay hollow, so the line stops at their rim.
    from <- switch(m$left, arrow = edge[1], open = m$from + inches_x(radius), m$from)
    to <- switch(m$right, arrow = edge[2], open = m$to - inches_x(radius), m$to)
    if (to > from) graphics::segments(from, y, to, y, col = colour, lwd = 3, lend = 1)
    if (m$left == "arrow") base_arrow(edge[1], y, -1, colour)
    if (m$right == "arrow") base_arrow(edge[2], y, 1, colour)
    for (side in c("left", "right")) if (m[[side]] %in% c("open", "closed")) {
      graphics::symbols(m[[c(left = "from", right = "to")[[side]]]], y, circles = 1, inches = radius, add = TRUE,
                        fg = colour, bg = if (m[[side]] == "closed") colour else NA, lwd = 2.5)
    }
  }
}

base_arrow <- function(x, y, direction, colour) {
  size <- 0.13 * graphics::par("cex")
  half <- size / 2 * diff(graphics::par("usr")[3:4]) / graphics::par("pin")[2]
  tail <- x - direction * inches_x(size)
  graphics::polygon(c(x + direction * inches_x(0.02), tail, tail), y + c(0, half, -half), col = colour, border = NA)
}

base_axes <- function(window, height, stat, type, colour) {
  soft <- tint(0.55)
  usr <- graphics::par("usr")
  size <- graphics::par("cex.axis")
  ticks <- axis_ticks(window, stat, type, function(label) graphics::strwidth(label, cex = size))
  graphics::segments(usr[1], 0, usr[2], 0, col = soft, xpd = NA)
  at <- pretty(c(0, height))
  graphics::axis(2, at = at[at <= 1.04 * height], col = soft, col.axis = text_colour("axis"))

  # Each label is its own call, because axis() drops labels it finds crowded.
  regular <- ticks[!ticks$statistic, ]
  graphics::axis(1, at = regular$at, labels = FALSE, lwd = 0, lwd.ticks = 1, col.ticks = soft)
  at <- stat[stat >= window[1] & stat <= window[2]]
  if (length(at)) graphics::axis(1, at = at, labels = FALSE, lwd = 0, lwd.ticks = 3, col.ticks = colour)
  for (i in which(nzchar(ticks$label))) {
    label <- ticks$label[i]
    graphics::axis(1, at = ticks$at[i], tick = FALSE, col.axis = text_colour("axis"),
                   labels = if (ticks$statistic[i]) as.expression(bquote(bold(.(label)))) else label)
  }
}

# Writes `above` under the title and `below` under the axis letter.
base_text <- function(title, above, letter, below, side) {
  # mtext() ignores the size of small panels, title() does not.
  size <- graphics::par("cex")
  write <- function(label, side, line, cex, part) {
    if (is.null(label)) return()
    graphics::mtext(as.expression(label), side, line = line, cex = size * fit_cex(label, cex), col = text_colour(part))
  }
  graphics::title(ylab = side, col.lab = text_colour("lab"))
  graphics::title(main = as.expression(title), line = if (is.null(above)) 1.5 else 2.5,
                  cex.main = fit_cex(title, graphics::par("cex.main")), col.main = text_colour("main"))
  write(above, 3, 0.4, 1.15, "main")
  write(letter, 1, 2.85, graphics::par("cex.lab"), "lab")
  write(below, 1, 4.05, graphics::par("cex.sub"), "sub")
}

draw_base <- function(x) {
  graphics::plot.new()
  on_every_size(base_panel, x)
}

base_panel <- function(x) {
  labels <- x$plot$labels
  graphics::plot.window(x$plot$window, c(0, 1.04 * x$plot$height), yaxs = "i")
  if (x$type == "discrete") base_bars(x) else base_curve(x)
  base_axes(x$plot$window, x$plot$height, x$stat, x$type, x$plot$outline)
  base_marks(x$plot$marks, x$plot$outline)
  base_text(labels$title$math, labels$statement$math, labels$x$math, labels$moments$math, labels$y)
}

# Comparisons -----------------------------------------------------------------

draw_base_comparison <- function(x) {
  graphics::plot.new()
  on_every_size(base_comparison_panel, x)
}

base_comparison_panel <- function(x) {
  # After par(xpd = NA), nothing would end the clip() below.
  old <- graphics::par(xpd = FALSE)
  on.exit(graphics::par(old))
  labels <- x$plot$labels
  window <- x$plot$window
  height <- x$plot$height
  ink <- graphics::par("fg")

  # The legend is measured first, so that it gets room of its own at the top.
  # Like the title, it may reach into the margins.
  graphics::plot.window(c(0, 1), c(0, 1), xaxs = "i", yaxs = "i")
  widest <- panel_width() / graphics::par("pin")[1]
  cex <- 1
  while (cex > 0.4 && base_legend(x, cex, plot = FALSE)$rect$w > widest) cex <- 0.96 * cex
  room <- min(base_legend(x, cex, plot = FALSE)$rect$h, 0.6)
  graphics::plot.window(window, c(0, 1.04 * height / (1 - room)), yaxs = "i")

  # Densities without an upper limit stop below the legend.
  usr <- graphics::par("usr")
  graphics::clip(usr[1], usr[2], 0, 1.04 * height)
  base_comparison_bars(x)
  base_comparison_curves(x)
  graphics::clip(usr[1], usr[2], usr[3], usr[4])
  base_axes(window, height, x$stat, if (any(is_discrete(x))) "discrete" else "continuous", ink)
  base_marks(x$plot$marks, ink)
  base_text(labels$title$math, labels$region$math, labels$x$math, NULL, labels$y)
  base_legend(x, cex)
}

base_legend <- function(x, cex, plot = TRUE) {
  discrete <- is_discrete(x)
  graphics::legend(
    "top", legend = as.expression(lapply(x$plot$labels$legend, `[[`, "math")), col = x$plot$colors,
    lty = ifelse(discrete, NA, seq_along(discrete)), lwd = 2.5, seg.len = 2.5,
    pch = ifelse(discrete, 15, NA), pt.cex = 1.8, cex = cex, bty = "n", plot = plot, xpd = NA
  )
}

base_comparison_bars <- function(x) {
  series <- which(is_discrete(x))
  thin <- graphics::par("pin")[1] / diff(graphics::par("usr")[1:2]) < 0.1 * length(series)
  shade <- bar_shades(x, overlap = thin && length(series) > 1)
  for (i in seq_along(series)) {
    d <- x$curves[[series[i]]]$data
    colour <- x$plot$colors[series[i]]
    # Bars stand side by side. Thin ones overlap and get an outline.
    width <- if (thin) 1 else 2 * bar_half / length(series)
    left <- if (thin) d$x - 0.5 else d$x - bar_half + (i - 1) * width
    graphics::rect(left, 0, left + width, d$y, border = NA,
                   col = ifelse(d$region, grDevices::adjustcolor(colour, shade[1]), grDevices::adjustcolor(colour, shade[2])))
    if (thin) graphics::lines(bar_steps(d), col = colour, lwd = 1.5)
  }
}

base_comparison_curves <- function(x) {
  series <- which(!is_discrete(x))
  for (i in series) {
    for (run in shaded_runs(capped_at(x$curves[[i]]$data, x$plot$height))) {
      graphics::polygon(c(run$x[1], run$x, run$x[nrow(run)]), c(0, run$y, 0),
                        col = grDevices::adjustcolor(x$plot$colors[i], area_shade), border = NA)
    }
  }
  for (i in series) {
    d <- capped_at(x$curves[[i]]$data, x$plot$height)
    graphics::lines(d$x, d$y, col = x$plot$colors[i], lty = i, lwd = 2.5)
  }
}
