# Turns a request into numbers, plot data and labels. Nothing here draws.

# Requests --------------------------------------------------------------------

check_params <- function(dist, params) {
  params <- as.list(params)
  known <- names(dist$defaults)
  if (length(params) != dist$params) {
    stop(sprintf(
      "%s needs %d parameter%s: %s. You supplied %d.", dist$name, dist$params,
      if (dist$params == 1) "" else "s",
      paste0("`", if (is.null(known)) dist$varsymbols else known, "`", collapse = ", "),
      length(params)
    ), call. = FALSE)
  }
  if (is.null(known)) {
    dist$init(params) # Stops when a value is not allowed.
    return(params)
  }

  # Names count: our own, those in the title, and those that R uses. A value
  # without one of them takes the first place that is left.
  given <- if (is.null(names(params))) rep("", length(params)) else names(params)
  place <- (match(given, c(known, dist$aliases)) - 1) %% length(known) + 1
  twice <- place[duplicated(place, incomparables = NA)]
  need(length(twice) == 0, sprintf("`%s` was given more than once.", known[twice[1]]))
  open <- is.na(place)
  place[open] <- setdiff(seq_along(known), place)
  params <- stats::setNames(params[order(place)], known)
  dist$init(params)

  strange <- setdiff(given[open], "")
  if (length(strange)) {
    warning(sprintf(
      "%s has no parameter%s %s. The values were used as %s.", dist$name, if (length(strange) > 1) "s" else "",
      paste0("`", strange, "`", collapse = ", "), params_label(dist, params)$text
    ), call. = FALSE)
  }
  params
}

# Two statistics are put in order, together with their inequalities.
check_request <- function(stat, section, strict) {
  need(is.character(section) && length(section) == 1 &&
         tolower(section) %in% c("lower", "bounded", "upper", "tails"),
       "`section` must be one of \"lower\", \"bounded\", \"upper\" or \"tails\".")
  section <- tolower(section)

  need(is.numeric(stat) && length(stat) > 0 && all(is.finite(stat)),
       "`stat` must be a number, or two numbers for a bounded or two-tailed region.")
  count <- if (section %in% c("bounded", "tails")) 2 else 1
  need(length(stat) == count, sprintf(
    "`section = \"%s\"` needs %s, but `stat` has %d. Try `stat = %s`.", section,
    if (count == 1) "one statistic" else "two statistics", length(stat),
    if (count == 1) "1" else "c(1, 2)"
  ))

  need(length(strict) %in% 1:2 && all(strict %in% c(0, 1)),
       "`strict` must be TRUE or FALSE, once or once per statistic.")
  strict <- rep_len(as.logical(strict), 2)[seq_len(count)]

  sorted <- order(stat)
  list(stat = as.numeric(stat)[sorted], section = section, strict = strict[sorted])
}

# Probabilities ---------------------------------------------------------------

# Values such as 0.1 * 3 * 10 miss a whole number by a rounding error.
snap <- function(x) ifelse(abs(x - round(x)) < 1e-7, round(x), x)

# P(X <= s), or P(X < s) when strict.
prob_below <- function(dist, params, s, strict) {
  if (dist$type == "discrete") s <- if (strict) ceiling(snap(s)) - 1 else floor(snap(s))
  dist$probability(s, params)
}

# P(X >= s), or P(X > s) when strict. The upper tail is asked for directly,
# because 1 - P(X <= s) rounds small tails to zero. Entries written by users
# may ignore `lower.tail`, so the two tails have to add up to one.
prob_above <- function(dist, params, s, strict) {
  if (dist$type == "discrete") s <- if (strict) floor(snap(s)) else ceiling(snap(s)) - 1
  below <- dist$probability(s, params)
  above <- tryCatch(dist$probability(s, params, lower.tail = FALSE), error = function(e) NA)
  if (isTRUE(abs(above + below - 1) < 1e-6)) above else 1 - below
}

region_probability <- function(dist, params, stat, section, strict) {
  below <- function(i, strict) prob_below(dist, params, stat[i], strict)
  above <- function(i, strict) prob_above(dist, params, stat[i], strict)
  switch(section,
    lower = below(1, strict[1]),
    upper = above(1, strict[1]),
    # Two tails that share a value cover everything, and that value counts once.
    tails = min(1, below(1, strict[1]) + above(2, strict[2])),
    # Subtracting the smaller tails keeps the most digits.
    bounded = max(0, if (below(1, TRUE) > 0.5) {
      above(1, strict[1]) - above(2, !strict[2])
    } else {
      below(2, strict[2]) - below(1, !strict[1])
    })
  )
}

# Whether the region holds any possible value. A computer rounds the smallest
# probabilities to zero, so the probability alone cannot tell.
can_happen <- function(dist, params, stat, section, strict) {
  support <- support_of(dist, params)
  discrete <- dist$type == "discrete"
  # Smallest and largest value of a piece that starts or ends at a statistic.
  first <- function(i) if (!discrete) stat[i] else if (strict[i]) floor(snap(stat[i])) + 1 else ceiling(snap(stat[i]))
  last <- function(i) if (!discrete) stat[i] else if (strict[i]) ceiling(snap(stat[i])) - 1 else floor(snap(stat[i]))
  meets <- function(from, to) {
    from <- max(from, support[1])
    to <- min(to, support[2])
    from < to || (discrete && from == to)
  }
  switch(section,
    lower = meets(-Inf, last(1)),
    upper = meets(first(1), Inf),
    bounded = meets(first(1), last(2)),
    tails = meets(-Inf, last(1)) || meets(first(2), Inf)
  )
}

# Axis ------------------------------------------------------------------------

support_of <- function(dist, params) {
  if (is.null(dist$support)) dist$quantile(c(0, 1), params) else dist$support(params)
}

# The smallest and largest value on the axis. It holds nearly all of the
# distribution, reaches the edges of the possible values when they are close,
# and stretches to a statistic that lies up to two axis widths away.
axis_range <- function(dist, params, stat = NULL) {
  discrete <- dist$type == "discrete"
  support <- support_of(dist, params)
  q <- dist$quantile(c(.0005, .25, .5, .75, .9995), params)

  # Heavy tails would squeeze everything else, so they are cut off.
  step <- if (discrete) 1 else 0
  low <- max(q[1], q[3] - 8 * max(q[3] - q[2], step))
  high <- min(q[5], q[3] + 8 * max(q[4] - q[3], step))
  if (high <= low && !discrete) {
    low <- q[1]
    high <- q[5]
  }

  near <- (high - low) * if (discrete) 0.25 else if (all(is.finite(support))) 10 else 0.25
  if (discrete) near <- max(near, 2)
  if (low - support[1] <= near) low <- support[1]
  if (support[2] - high <= near) high <- support[2]
  if (discrete) {
    high <- min(max(high, low + 4), support[2])
    low <- max(min(low, high - 4), support[1])
  }

  # Room is left past the statistic for an arrow, unless nothing lies there.
  reach <- 2 * (high - low)
  for (s in stat) {
    if (s < low && s >= low - reach) {
      low <- max(s - 0.05 * (high - s), min(s, support[1]))
      if (discrete) low <- floor(low)
    }
    if (s > high && s <= high + reach) {
      high <- min(s + 0.05 * (s - low), if (s < support[2]) support[2] else Inf)
      if (discrete) high <- ceiling(high)
    }
  }
  c(low, high)
}

# Bars reach 0.4 to either side of their value, and the axis a little further.
bar_half <- 0.4
pad_window <- function(range, type) if (type == "discrete") range + c(-0.5, 0.5) else range

# Data ------------------------------------------------------------------------

in_region <- function(x, stat, section, strict) {
  if (length(stat) == 0) return(rep(FALSE, length(x)))
  below <- function(i) if (strict[i]) x < stat[i] else x <= stat[i]
  above <- function(i) if (strict[i]) x > stat[i] else x >= stat[i]
  switch(section,
    lower = below(1),
    upper = above(1),
    bounded = above(1) & below(2),
    tails = below(1) | above(2)
  )
}

plot_data <- function(dist, params, range, stat, section, strict) {
  if (dist$type == "discrete") {
    x <- seq(range[1], range[2])
    y <- dist$density(x, params)
    if (length(stat)) stat <- snap(stat)
    return(data.frame(x = x, y = y, region = in_region(x, stat, section, strict)))
  }

  # Even steps draw the tails and quantiles draw the peaks. The statistics get
  # a point of their own, so the shaded region ends exactly there.
  support <- support_of(dist, params)
  x <- c(seq(range[1], range[2], length.out = 401), dist$quantile(seq(0.005, 0.995, 0.005), params), stat, support)
  x <- sort(unique(x[is.finite(x) & x >= range[1] & x <= range[2]]))
  y <- dist$density(x, params)

  # A density that jumps at the edge of its support is drawn down to zero.
  first <- x == support[1] & y > 0
  last <- x == support[2] & y > 0
  x <- c(x[first], x, x[last])
  y <- c(y[first] * 0, y, y[last] * 0)
  y[is.nan(y)] <- 0 # Inf * 0
  # A single point has no area, so `<` and `<=` shade the same region.
  data.frame(x = x, y = y, region = in_region(x, stat, section, c(FALSE, FALSE)))
}

# The highest value to draw. Some densities grow without limit at the edge of
# their range. Those are cut near the height they have just inside the axis.
plot_height <- function(data) {
  if (all(is.finite(data$y))) return(max(data$y))
  reach <- range(data$x[data$y > 0])
  inside <- reach + c(0.02, -0.02) * diff(reach)
  1.25 * max(data$y[data$x >= inside[1] & data$x <= inside[2]])
}

# Marks -----------------------------------------------------------------------

# The number line below the axis, one row per piece of the region. Ends are
# "open" or "closed" at a statistic, "arrow" where the distribution goes on
# past the axis, and "end" where there is nothing more to come.
region_marks <- function(dist, params, window, stat, section, strict) {
  support <- support_of(dist, params)
  half <- if (dist$type == "discrete") bar_half else 0
  kind <- ifelse(strict, "open", "closed")

  # Each side of the axis: where a line without a statistic stops, and how.
  goes_on <- c(support[1] < window[1], support[2] > window[2])
  edge <- c(max(window[1], support[1] - half), min(window[2], support[2] + half))
  edge_kind <- ifelse(goes_on, "arrow", "end")

  piece <- function(i, j) {
    from <- if (is.na(i)) -Inf else stat[i]
    to <- if (is.na(j)) Inf else stat[j]
    left <- if (is.na(i)) edge_kind[1] else kind[i]
    right <- if (is.na(j)) edge_kind[2] else kind[j]
    if (from < window[1]) { from <- edge[1]; left <- edge_kind[1] }
    if (to > window[2]) { to <- edge[2]; right <- edge_kind[2] }

    # The whole piece lies past one side: point to it, or skip it if empty.
    if (from > window[2] || to < window[1]) {
      side <- if (from > window[2]) 2 else 1
      if (!goes_on[side]) return(NULL)
      return(data.frame(from = edge[side], to = edge[side],
                        left = c("arrow", "end")[side], right = c("end", "arrow")[side]))
    }
    # No possible value on this side of the statistic: only the dot is left.
    if (from > to) {
      if (is.na(i)) { from <- to; left <- "end" } else { to <- from; right <- "end" }
    }
    data.frame(from = from, to = to, left = left, right = right)
  }

  out <- switch(section,
    lower = piece(NA, 1),
    upper = piece(1, NA),
    bounded = piece(1, 2),
    tails = rbind(piece(NA, 1), piece(2, NA))
  )
  if (is.null(out)) {
    out <- data.frame(from = numeric(), to = numeric(), left = character(), right = character())
  }
  out
}

# Everything together ---------------------------------------------------------

entry_fields <- c("type", "name", "variable", "varsymbols", "params", "init", "density", "probability", "quantile")

# Mean and variance as numbers. Entries written by users may hold text.
moments_of <- function(dist, params) {
  m <- suppressWarnings(as.numeric(dist$init(params)))
  m[is.na(m)] <- NaN
  m
}

describe_plot <- function(dist, stat, params, section, strict = FALSE, fill = NULL, outline = NULL) {
  absent <- setdiff(entry_fields, names(dist))
  need(length(absent) == 0, sprintf("`dist` has no %s.", paste0("`", absent, "`", collapse = ", ")))
  params <- check_params(dist, params)
  request <- check_request(stat, section, strict)
  stat <- request$stat
  section <- request$section
  strict <- request$strict

  range <- axis_range(dist, params, stat)
  window <- pad_window(range, dist$type)
  data <- plot_data(dist, params, range, stat, section, strict)
  moments <- moments_of(dist, params)
  variable <- tolower(variable_of(dist, params))

  structure(list(
    distribution = dist$name,
    type = dist$type,
    params = params,
    stat = stat,
    section = section,
    strict = strict,
    probability = region_probability(dist, params, stat, section, strict),
    mean = moments[1],
    variance = moments[2],
    data = data,
    plot = list(
      window = window,
      height = plot_height(data),
      marks = region_marks(dist, params, window, stat, section, strict),
      labels = list(
        title = title_label(dist, params),
        statement = statement(dist, params, stat, section, strict),
        moments = moments_label(moments[1], moments[2], params),
        x = list(math = symbol_math(variable), text = variable),
        y = if (dist$type == "discrete") "Probability" else "Probability density"
      ),
      fill = pick_colour(fill, "fill", "#13294B"),
      outline = pick_colour(outline, "outline", "#FF5F05")
    )
  ), class = "visualize")
}

# An argument wins over the option of the same name, and that over the default.
pick <- function(value, name, default) {
  if (is.null(value)) getOption(paste0("visualize.", name), default) else value
}

pick_colour <- function(value, name, default) {
  value <- pick(value, name, default)
  known <- tryCatch(is.matrix(grDevices::col2rgb(value)), error = function(e) FALSE)
  need(known && length(value) == 1,
       sprintf("`%s` must be one color, such as \"steelblue\" or \"#13294B\".", name))
  value
}
