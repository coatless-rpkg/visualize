# Geometry that both drawing engines share.

# Axis labels -----------------------------------------------------------------

# Positions and labels for the x axis. Ticks step evenly, and every statistic
# gets one of its own. A label that would touch the label of a statistic is
# left empty. `width` returns the width of a label in axis units.
axis_ticks <- function(window, stat, type, width) {
  gap <- width("0")
  too_close <- function(a, label_a, b, label_b) {
    abs(a - b) < (width(label_a) + width(label_b)) / 2 + gap
  }

  # Statistics. Two that would touch share one label halfway between them.
  stat <- unique(stat[stat >= window[1] & stat <= window[2]])
  shown <- data.frame(at = stat, label = vapply(stat, number_text, ""), statistic = rep(TRUE, length(stat)))
  if (nrow(shown) == 2 && too_close(shown$at[1], shown$label[1], shown$at[2], shown$label[2])) {
    shown <- data.frame(at = mean(shown$at), label = paste(shown$label, collapse = ", "), statistic = TRUE)
  }

  # Out there, R has no exact whole numbers anymore.
  if (diff(window) > 1e15) type <- "continuous"
  if (type == "discrete") {
    range <- c(ceiling(window[1]), floor(window[2]))
    steps <- c(1, 2, 5) * rep(10^(0:15), each = 3)
    widest <- max(width(format(range, scientific = FALSE, trim = TRUE)))
    step <- steps[steps >= widest + gap][1]
    at <- seq(ceiling(range[1] / step), floor(range[2] / step)) * step
  } else {
    # Fewer labels until they stand apart.
    for (n in 6:1) {
      at <- pretty(window, n)
      at <- zapsmall(at[at >= window[1] & at <= window[2]], 12)
      if (length(at) < 2 || min(diff(at)) >= max(width(format(at, trim = TRUE, digits = 12))) + gap) break
    }
  }
  label <- format(at, trim = TRUE, digits = 12, scientific = if (type == "discrete") FALSE else NA)
  regular <- data.frame(at = at, label = label, statistic = rep(FALSE, length(at)))
  for (s in stat) regular <- regular[abs(regular$at - s) > gap, ]
  for (i in seq_len(nrow(shown))) {
    regular$label[too_close(regular$at, regular$label, shown$at[i], shown$label[i])] <- ""
  }
  rbind(regular, shown)
}

# Shaded regions --------------------------------------------------------------

# Some densities have no upper limit. Cut above the plot, they leave through
# its top.
capped_at <- function(data, height) {
  data$y <- pmin(data$y, 2 * height)
  data
}

# Runs of shaded rows, one data frame per run.
shaded_runs <- function(data) {
  run <- cumsum(c(TRUE, diff(data$region) != 0))
  unname(split(data[data$region, ], run[data$region]))
}

# The edge of a shaded region: along the curve, and down to the axis wherever
# a statistic cuts it off.
region_edge <- function(run, stat) {
  ends <- run$x[c(1, nrow(run))]
  x <- c(if (ends[1] %in% stat) ends[1], run$x, if (ends[2] %in% stat) ends[2])
  y <- c(if (ends[1] %in% stat) 0, run$y, if (ends[2] %in% stat) 0)
  data.frame(x = x, y = y)
}

# The outline around bars that touch.
bar_steps <- function(run) {
  x <- rep(run$x, each = 2) + c(-0.5, 0.5)
  data.frame(x = c(x[1], x, x[length(x)]), y = c(0, rep(run$y, each = 2), 0))
}

# Comparisons -----------------------------------------------------------------

is_discrete <- function(x) vapply(x$curves, function(curve) curve$type == "discrete", NA)

# How solid the bars of a comparison are, inside and outside of the region.
# They are lighter where a curve or other bars have to show through.
bar_shades <- function(x, overlap) {
  crowded <- overlap || !all(is_discrete(x))
  if (is.null(x$stat)) rep(if (crowded) 0.35 else 0.75, 2) else c(if (crowded) 0.6 else 0.9, 0.25)
}

# Areas under several curves overlap, so they stay light.
area_shade <- 0.2
