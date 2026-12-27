# Draws a description with ggplot2.

# Inside of aes(), ggplot2 puts the data of the layer in its place.
.data <- NULL

need_ggplot2 <- function() need_packages("ggplot2", "`engine = \"ggplot2\"`")

draw_ggplot2 <- function(x) {
  need_ggplot2()
  labels <- x$plot$labels
  ggplot2::ggplot(capped_at(x$data, x$plot$height), ggplot2::aes(.data$x, .data$y)) +
    (if (x$type == "discrete") gg_bars(x) else gg_curve(x)) +
    gg_annotation(gg_marks(x$plot$marks, x$stat, x$plot$window, x$plot$outline), x$plot$window) +
    gg_axes(x$plot$window, x$stat, x$type, x$plot$height, x$plot$marks) +
    gg_labels(labels$title$math, labels$statement$math, labels$x$math, labels$y, labels$moments$math,
              alt = c(labels$title$text, labels$statement$text, labels$moments$text)) +
    house_theme() +
    gg_layout()
}

# Pieces ----------------------------------------------------------------------

gg_bars <- function(x) {
  shaded <- x$data[x$data$region & x$data$y > 0, ]
  others <- x$data[!x$data$region, ]
  # With many values, bars stand together and the region shares one outline.
  thin <- nrow(x$data) > 45
  width <- if (thin) 1 else 2 * bar_half
  list(
    ggplot2::geom_col(data = others, width = width, fill = "grey50", alpha = 0.25),
    ggplot2::geom_col(data = shaded, width = width, fill = x$plot$fill,
                      colour = if (thin) NA else x$plot$outline, linewidth = 0.8),
    if (thin) gg_paths(lapply(shaded_runs(x$data), bar_steps), x$plot$outline, 0.8)
  )
}

gg_curve <- function(x) {
  data <- capped_at(x$data, x$plot$height)
  runs <- shaded_runs(data)
  shaded <- do.call(rbind, Map(function(run, i) transform(run, run = i), runs, seq_along(runs)))
  list(
    if (length(runs)) ggplot2::geom_area(ggplot2::aes(group = .data$run), shaded, fill = x$plot$fill,
                                         stat = "identity", position = "identity"),
    ggplot2::geom_path(colour = "grey50", linewidth = 0.8),
    gg_paths(lapply(runs, region_edge, stat = x$stat), x$plot$outline, 1.2)
  )
}

gg_paths <- function(paths, colour, linewidth) {
  if (length(paths) == 0) return(NULL)
  paths <- do.call(rbind, Map(function(path, i) data.frame(path, path = i), paths, seq_along(paths)))
  ggplot2::geom_path(ggplot2::aes(group = .data$path), paths, colour = colour, linewidth = linewidth)
}

# The number line below the axis. Its viewport spans the window, so a value is
# a fraction of its width whatever the axis limits are. Clipping is switched
# off for the marks alone.
gg_marks <- function(marks, stat, window, colour) {
  y <- grid::unit(-24, "pt")
  radius <- grid::unit(3.6, "pt")
  at <- function(value) grid::unit((value - window[1]) / diff(window), "npc")
  line <- function(from, to) {
    grid::segmentsGrob(from, y, to, y, gp = grid::gpar(col = colour, lwd = 3, lineend = "butt"))
  }
  arrow <- function(value, direction) {
    tip <- at(value) + direction * grid::unit(12, "pt")
    tail <- at(value) + direction * grid::unit(5, "pt")
    grid::polygonGrob(grid::unit.c(tip, tail, tail), y + grid::unit(c(0, 4, -4), "pt"),
                      gp = grid::gpar(fill = colour, col = NA))
  }
  dot <- function(value, kind) {
    grid::circleGrob(at(value), y, radius,
                     gp = grid::gpar(col = colour, fill = if (kind == "closed") colour else NA, lwd = 2.5))
  }

  grobs <- list()
  for (i in seq_len(nrow(marks))) {
    m <- marks[i, ]
    # Open dots stay hollow, so the line stops at their rim.
    from <- at(m$from) + switch(m$left, arrow = grid::unit(-6, "pt"), open = radius, grid::unit(0, "pt"))
    to <- at(m$to) + switch(m$right, arrow = grid::unit(6, "pt"), open = -1 * radius, grid::unit(0, "pt"))
    if (m$to > m$from || "arrow" %in% c(m$left, m$right)) grobs <- c(grobs, list(line(from, to)))
    if (m$left == "arrow") grobs <- c(grobs, list(arrow(m$from, -1)))
    if (m$right == "arrow") grobs <- c(grobs, list(arrow(m$to, 1)))
    if (m$left %in% c("open", "closed")) grobs <- c(grobs, list(dot(m$from, m$left)))
    if (m$right %in% c("open", "closed")) grobs <- c(grobs, list(dot(m$to, m$right)))
  }

  ticks <- lapply(stat[stat >= window[1] & stat <= window[2]], function(s) {
    grid::segmentsGrob(at(s), 0, at(s), grid::unit(-3.5, "pt"), gp = grid::gpar(col = colour, lwd = 3, lineend = "butt"))
  })
  grid::gTree(children = do.call(grid::gList, c(ticks, grobs)), vp = grid::viewport(clip = "off", name = "visualize-marks"))
}

# annotation_custom() replaces the viewport of its grob, so the marks go
# inside another one and keep theirs.
gg_annotation <- function(marks, window) {
  ggplot2::annotation_custom(grid::grobTree(marks), window[1], window[2], -Inf, -Inf)
}

gg_axes <- function(window, stat, type, height, marks) {
  # The size of the plot is not known yet. This assumes one of 4.5 inches.
  ticks <- axis_ticks(window, stat, type, function(label) 0.018 * diff(window) * nchar(label))
  labels <- Map(function(label, statistic) {
    if (statistic) label <- bquote(bold(.(label)))
    # The empty second line keeps room for the marks, also in other themes.
    if (nrow(marks)) bquote(atop(.(label), phantom("0"))) else label
  }, ticks$label, ticks$statistic)
  list(
    ggplot2::scale_x_continuous(breaks = ticks$at, labels = as.expression(unname(labels))),
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0, 0.04))),
    ggplot2::coord_cartesian(ylim = c(0, height), default = TRUE)
  )
}

gg_labels <- function(title, above, letter, y, below, alt) {
  math <- function(label) if (!is.null(label)) as.expression(label)
  ggplot2::labs(
    title = math(title), subtitle = math(above), x = math(letter), y = y, caption = math(below),
    alt = paste0(paste(alt, collapse = ". "), ".")
  )
}

# A theme chosen with theme_set() wins over ours.
house_theme <- function() {
  current <- ggplot2::theme_get()
  if (isTRUE(all.equal(current, ggplot2::theme_grey()))) ggplot2::theme_minimal() else current
}

gg_layout <- function() {
  ggplot2::theme(
    plot.title = ggplot2::element_text(hjust = 0.5),
    plot.subtitle = ggplot2::element_text(hjust = 0.5),
    plot.caption = ggplot2::element_text(hjust = 0.5, size = ggplot2::rel(1)),
    panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank()
  )
}

# Comparisons -----------------------------------------------------------------

draw_ggplot2_comparison <- function(x) {
  need_ggplot2()
  labels <- x$plot$labels
  discrete <- is_discrete(x)
  data <- do.call(rbind, Map(function(curve, i) {
    data.frame(capped_at(curve$data, x$plot$height), series = i)
  }, x$curves, seq_along(x$curves)))
  data$series <- factor(data$series, seq_along(x$curves))
  bars <- data[data$series %in% which(discrete), ]
  curves <- data[data$series %in% which(!discrete), ]
  type <- if (any(discrete)) "discrete" else "continuous"

  ggplot2::ggplot(data, ggplot2::aes(.data$x, .data$y)) +
    (if (any(discrete)) gg_comparison_bars(x, bars)) +
    (if (!all(discrete)) gg_comparison_curves(curves)) +
    gg_annotation(gg_marks(x$plot$marks, x$stat, x$plot$window, "grey40"), x$plot$window) +
    gg_axes(x$plot$window, x$stat, type, x$plot$height, x$plot$marks) +
    gg_legend(x) +
    gg_labels(labels$title$math, labels$region$math, labels$x$math, labels$y, NULL,
              alt = c(labels$title$text, labels$region$text, vapply(labels$legend, `[[`, "", "text"))) +
    house_theme() +
    gg_layout() +
    # Wide keys, so that line types can be told apart.
    ggplot2::theme(legend.position = "top", legend.direction = "vertical",
                   legend.key.width = grid::unit(2.4, "lines"), legend.key.height = grid::unit(1, "lines"))
}

gg_comparison_bars <- function(x, bars) {
  count <- length(unique(bars$series))
  thin <- diff(x$plot$window) * count > 45
  shade <- bar_shades(x, overlap = thin && count > 1)
  # Bars stand side by side. Thin ones overlap and get an outline.
  list(
    ggplot2::geom_col(ggplot2::aes(fill = .data$series, alpha = .data$region), bars, width = if (thin) 1 else 2 * bar_half,
                      position = if (thin) "identity" else ggplot2::position_dodge(width = 2 * bar_half)),
    if (thin) {
      steps <- do.call(rbind, lapply(split(bars, bars$series, drop = TRUE), function(d) {
        data.frame(bar_steps(d), series = d$series[1])
      }))
      ggplot2::geom_path(ggplot2::aes(colour = .data$series), steps, linewidth = 0.5, show.legend = FALSE)
    },
    ggplot2::scale_alpha_manual(values = c(`TRUE` = shade[1], `FALSE` = shade[2]), guide = "none")
  )
}

gg_comparison_curves <- function(curves) {
  shaded <- do.call(rbind, lapply(split(curves, curves$series, drop = TRUE), function(d) {
    runs <- shaded_runs(d)
    do.call(rbind, Map(function(run, i) transform(run, run = i), runs, seq_along(runs)))
  }))
  list(
    if (!is.null(shaded)) {
      ggplot2::geom_area(ggplot2::aes(fill = .data$series, group = interaction(.data$series, .data$run)), shaded,
                         alpha = area_shade, stat = "identity", position = "identity", show.legend = FALSE)
    },
    ggplot2::geom_path(ggplot2::aes(colour = .data$series, linetype = .data$series), curves, linewidth = 1)
  )
}

# One legend for the bars and the curves. ggplot2 merges the three scales,
# because their names and labels agree.
gg_legend <- function(x) {
  discrete <- is_discrete(x)
  colors <- x$plot$colors
  series <- as.character(seq_along(colors))
  text <- as.expression(lapply(x$plot$labels$legend, `[[`, "math"))
  scale <- function(make, values) make(name = NULL, values = stats::setNames(values, series), limits = series, labels = text)
  key <- ggplot2::guide_legend(override.aes = list(
    fill = ifelse(discrete, colors, NA), linetype = ifelse(discrete, 0, seq_along(colors)), alpha = 1
  ))
  list(
    scale(ggplot2::scale_colour_manual, colors),
    scale(ggplot2::scale_fill_manual, colors),
    scale(ggplot2::scale_linetype_manual, seq_along(colors)),
    ggplot2::guides(colour = key)
  )
}
