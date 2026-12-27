# Draws the annotated figures of the articles and the README into man/figures,
# each in a light and a dark version. Curves, bars and numbers come from the
# package, so the figures never disagree with its graphs.
#
# Run it from the folder of the package, with this version installed:
#   Rscript data-raw/figures.R

library(visualize)

themes <- list(
  light = list(
    ink = "#1F2937", soft = "#56606F", leader = "#94A0B1", card = "#FFFFFF", edge = "#D8DEE8", tint = "#EEF2F8",
    rest = "#DDE2E9", curve = "#6B7280", fill = "#13294B", mark = "#FF5F05", accent = "#C2410C"
  ),
  dark = list(
    ink = "#E8EBF0", soft = "#B1BAC7", leader = "#75818F", card = "#1A1F27", edge = "#3D4654", tint = "#263244",
    rest = "#3C4553", curve = "#A6B0BD", fill = "#3577C4", mark = "#FF7A2E", accent = "#FF9A5C"
  )
)

# Pieces ----------------------------------------------------------------------

num <- function(x) formatC(round(x, 1) + 0, format = "f", digits = 1, drop0trailing = TRUE)

# Turns `P(4 < X <= 8)` into text with real signs and slanted variables.
typeset <- function(x) {
  x <- gsub("<", "&lt;", gsub(">=", "\u2265", gsub("<=", "\u2264", x)))
  gsub("(?<![A-Za-z])([XZT])(?![A-Za-z])", "<tspan font-style=\"italic\">\\1</tspan>", x, perl = TRUE)
}

words <- function(x, y, label, color, size = 14, weight = 400, anchor = "start", code = FALSE) {
  sprintf(
    "<text x=\"%s\" y=\"%s\" fill=\"%s\" font-size=\"%s\"%s%s%s>%s</text>", num(x), num(y), color, size,
    if (weight == 400) "" else sprintf(" font-weight=\"%d\"", weight),
    if (anchor == "start") "" else sprintf(" text-anchor=\"%s\"", anchor),
    if (code) " font-family=\"ui-monospace, 'SF Mono', Menlo, Consolas, monospace\"" else "", label
  )
}

path <- function(d, fill = "none", stroke = "none", width = 2, more = "") {
  sprintf(
    "<path d=\"%s\" fill=\"%s\"%s%s/>", d, fill,
    if (stroke == "none") "" else sprintf(" stroke=\"%s\" stroke-width=\"%s\"", stroke, width),
    if (nzchar(more)) paste0(" ", more) else ""
  )
}

through <- function(x, y) paste0("M", paste(num(x), num(y), collapse = "L"))

# Leaves out points that a straight line passes through anyway.
thin <- function(x, y, tolerance = 0.1) {
  keep <- seq_along(x) %in% c(1, length(x))
  todo <- list(c(1, length(x)))
  while (length(todo) > 0) {
    ends <- todo[[1]]
    todo <- todo[-1]
    if (diff(ends) < 2) next
    i <- (ends[1] + 1):(ends[2] - 1)
    run <- diff(x[ends])
    rise <- diff(y[ends])
    away <- abs(rise * (x[i] - x[ends[1]]) - run * (y[i] - y[ends[1]])) / max(sqrt(run^2 + rise^2), 1e-9)
    if (max(away) <= tolerance) next
    middle <- i[which.max(away)]
    keep[middle] <- TRUE
    todo <- c(todo, list(c(ends[1], middle), c(middle, ends[2])))
  }
  list(x = x[keep], y = y[keep])
}

card <- function(theme, x, y, width, height, fill = theme$card) {
  sprintf("<rect x=\"%s\" y=\"%s\" width=\"%s\" height=\"%s\" rx=\"10\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1.5\"/>",
          num(x), num(y), num(width), num(height), fill, theme$edge)
}

# A dashed line from a note to what it explains.
leader <- function(theme, x, y) {
  c(path(through(x, y), stroke = theme$leader, width = 1.5, more = "stroke-dasharray=\"2 4\" stroke-linecap=\"round\""),
    sprintf("<circle cx=\"%s\" cy=\"%s\" r=\"2.5\" fill=\"%s\"/>", num(utils::tail(x, 1)), num(utils::tail(y, 1)), theme$leader))
}

# A bold name with an explanation of one or two lines below it.
note <- function(theme, x, y, name, lines, anchor = "start") {
  c(words(x, y, name, theme$ink, 14.5, 600, anchor),
    vapply(seq_along(lines), function(i) words(x, y + 1 + 18 * i, lines[i], theme$soft, 13, anchor = anchor), ""))
}

svg <- function(width, height, label, body) {
  paste0(
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 ", width, " ", height,
    "\" font-family=\"system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif\" role=\"img\" aria-label=\"", label, "\">\n",
    paste(body, collapse = "\n"), "\n</svg>\n"
  )
}

# Graphs ----------------------------------------------------------------------

# The intervals that a region consists of.
pieces <- function(x) {
  s <- x$stat
  switch(x$section, lower = list(c(-Inf, s)), upper = list(c(s, Inf)), bounded = list(s), tails = list(c(-Inf, s[1]), c(s[2], Inf)))
}

# A small version of the package's graph of `x`, between `left` and `right` and
# on top of `base`. Returns what it drew and where values lie on the page.
graph <- function(theme, x, left, right, top, base, ticks = NULL, half = 0.4, line = TRUE, size = 13, range = NULL, height = NULL) {
  data <- x$data
  if (is.null(range)) range <- base::range(data$x) + if (x$type == "discrete") c(-0.5, 0.5) else c(0, 0)
  data <- data[data$x >= range[1] & data$x <= range[2], ]
  if (is.null(height)) height <- max(data$y)
  at <- function(v) left + (v - range[1]) / diff(range) * (right - left)
  up <- function(v) base - v / height * (base - top)
  out <- NULL

  if (x$type == "discrete") {
    bar <- function(rows, fill, stroke) {
      d <- sprintf("M%s %sV%sH%sV%sZ", num(at(rows$x - half)), num(base), num(up(rows$y)), num(at(rows$x + half)), num(base))
      if (nrow(rows) > 0) path(paste(d, collapse = ""), fill, stroke, 1.75)
    }
    out <- c(bar(data[!data$region, ], theme$rest, if (half < 0.5) "none" else theme$card), bar(data[data$region, ], theme$fill, theme$mark))
  } else {
    part <- function(from, to) {
      rows <- data[data$x >= from & data$x <= to, ]
      thin(at(rows$x), up(rows$y))
    }
    whole <- part(-Inf, Inf)
    out <- path(through(whole$x, whole$y), stroke = theme$curve, width = 1.75)
    if (length(x$stat) > 0) for (piece in pieces(x)) {
      p <- part(piece[1], piece[2])
      ends <- base::range(p$x)
      edge <- paste0(if (is.finite(piece[1])) paste0("M", num(ends[1]), " ", num(base), "L") else "M",
                     substring(through(p$x, p$y), 2), if (is.finite(piece[2])) paste0("V", num(base)))
      out <- c(out, path(paste0(through(p$x, p$y), "V", num(base), "H", num(ends[1]), "Z"), theme$fill),
               path(edge, stroke = theme$mark, width = 2.25, more = "stroke-linejoin=\"round\""))
    }
  }
  out <- c(out, path(sprintf("M%s %sH%s", num(left - 6), num(base), num(right + 6)), stroke = theme$curve, width = 1.25))

  far <- function(v) length(x$stat) == 0 || min(abs(at(v) - at(x$stat))) > 15
  for (v in ticks) if (far(v)) out <- c(out, words(at(v), base + size + 6, v, theme$soft, size, anchor = "middle"))
  for (v in x$stat) out <- c(out, words(at(v), base + size + 6, v, theme$ink, size, 700, "middle"))

  # The number line, with the ends that the package gives it.
  below <- base + size + 18
  if (line && length(x$stat) > 0) {
    marks <- x$plot$marks
    from <- at(pmax(marks$from, range[1]))
    to <- at(pmin(marks$to, range[2]))
    out <- c(out, path(paste0("M", num(from), " ", num(below), "H", num(to), collapse = ""), stroke = theme$mark, width = 2.5))
    for (i in which(marks$left == "arrow")) out <- c(out, path(sprintf("M%s %sl10 -5v10z", num(from[i] - 4), num(below)), theme$mark))
    for (i in which(marks$right == "arrow")) out <- c(out, path(sprintf("M%s %sl-10 -5v10z", num(to[i] + 4), num(below)), theme$mark))
    out <- c(out, sprintf("<circle cx=\"%s\" cy=\"%s\" r=\"5\" fill=\"%s\" stroke=\"%s\" stroke-width=\"2.5\"/>", num(at(x$stat)),
                          num(below), ifelse(x$strict, theme$card, theme$mark), theme$mark))
  }
  list(svg = out, at = at, up = up, below = below)
}

# A picture of the shape alone, for guides and maps.
icon <- function(theme, dist, params, left, right, top, base, range = NULL) {
  x <- visualize.it(dist, 0, params, "lower", engine = "none")
  x$stat <- numeric()
  x$data$region <- FALSE
  theme$rest <- theme$fill
  theme$curve <- if (x$type == "discrete") theme$edge else theme$fill
  out <- graph(theme, x, left, right, top, base, range = range, half = 0.38)$svg
  if (x$type == "discrete") return(out)
  c(sub("fill=\"none\"", sprintf("fill=\"%s\" fill-opacity=\"0.22\"", theme$fill), out[1]), out[-1])
}

three <- function(p) formatC(p, format = "f", digits = 3)
answer <- function(x) typeset(x$plot$labels$statement$text)

# Figures ---------------------------------------------------------------------

figures <- list()

figures$anatomy <- function(theme) {
  x <- visualize.binom(c(4, 8), size = 12, prob = 0.5, section = "bounded", strict = c(TRUE, FALSE), engine = "none")
  g <- graph(theme, x, 238, 522, 108, 322, ticks = 0:12, size = 13)
  mid <- 380
  slanted <- function(x) sprintf("<tspan font-style=\"italic\">%s</tspan>", x)
  body <- c(
    card(theme, 212, 8, 336, 418), g$svg,
    words(mid, 44, sprintf("<tspan font-weight=\"700\">Binomial distribution</tspan>, %s = 12, %s = 0.5", slanted("n"), slanted("p")),
          theme$ink, 15.5, anchor = "middle"),
    words(mid, 74, answer(x), theme$ink, 15.5, anchor = "middle"),
    words(mid, g$below + 28, slanted("x"), theme$ink, 14, anchor = "middle"),
    words(mid, g$below + 52, sprintf("\u03bc = %s, \u03c3\u00b2 = %s", x$mean, x$variance), theme$ink, 14, anchor = "middle"),

    leader(theme, c(150, 236), c(39, 39)),
    note(theme, 18, 44, "The distribution", "and its parameters"),
    leader(theme, c(150, g$at(3)), c(214, g$up(0.028))),
    note(theme, 18, 206, "Gray bars", c("Values outside of", "the region")),
    leader(theme, c(150, g$at(4) - 10), c(g$below, g$below)),
    note(theme, 18, g$below - 4, "Open dot: &lt;", "4 is left out"),

    leader(theme, c(604, 472), c(69, 69)),
    note(theme, 612, 74, "The probability", c("73.3% of all values", "are above 4 and at", "most 8")),
    leader(theme, c(604, g$at(8) + 4), c(200, g$up(0.085))),
    note(theme, 612, 192, "Filled bars", c("Their heights add", paste("up to", three(x$probability)))),
    leader(theme, c(604, g$at(8) + 10), c(g$below, g$below)),
    note(theme, 612, g$below - 24, "Solid dot: \u2264", "8 counts"),
    leader(theme, c(604, 440), c(g$below + 47, g$below + 47)),
    note(theme, 612, g$below + 40, "Mean and variance", "of all values")
  )
  svg(760, 434, paste(
    "An annotated graph of a binomial distribution with 12 trials and a success probability of 0.5.",
    "The title names the distribution and its parameters. Below it stands the question and its answer: the probability",
    "of more than 4 and at most 8 is 0.733. The bars from 5 to 8 are filled, and their heights add up to 0.733. The",
    "other bars are gray. On the number line below the axis, an open dot at 4 means that 4 is left out, and a solid",
    "dot at 8 means that 8 counts. The last line gives the mean, 6, and the variance, 3."
  ), body)
}

figures$regions <- function(theme) {
  one <- function(column, row, name, section, stat) {
    left <- 10 + 375 * column
    top <- 10 + 236 * row
    x <- visualize.norm(stat, section = section, engine = "none")
    c(card(theme, left, top, 365, 224),
      words(left + 18, top + 31, name, theme$ink, 15.5, 600),
      words(left + 347, top + 31, sprintf("section = \"%s\"", section), theme$soft, 12.5, anchor = "end", code = TRUE),
      graph(theme, x, left + 42, left + 323, top + 50, top + 146, ticks = -3:3)$svg,
      words(left + 182.5, top + 208, answer(x), theme$ink, 15, anchor = "middle"))
  }
  svg(760, 480, paste(
    "Four graphs of the standard normal distribution, one for each value of section. Lower tail: everything up to 1 is",
    "filled, probability 0.841. Between: from minus 1 to 1, probability 0.683. Upper tail: everything from 1 on,",
    "probability 0.159. Both tails: everything up to minus 1 and from 1 on, probability 0.317."
  ), c(one(0, 0, "Lower tail", "lower", 1), one(1, 0, "Between", "bounded", c(-1, 1)),
       one(0, 1, "Upper tail", "upper", 1), one(1, 1, "Both tails", "tails", c(-1, 1))))
}

figures$`strict-bounds` <- function(theme) {
  pois <- function(strict) visualize.pois(3, lambda = 3, strict = strict, engine = "none")
  with <- pois(FALSE)
  without <- pois(TRUE)
  norm <- visualize.norm(1, engine = "none")
  panel <- function(left, name, x, lines, ticks) {
    g <- graph(theme, x, left + 24, left + 216, 74, 196, ticks = ticks, range = if (x$type == "discrete") c(-0.5, 8.5))
    c(card(theme, left, 10, 240, 318), words(left + 120, 42, name, theme$ink, 15.5, 600, "middle"), g$svg,
      words(left + 120, 262, answer(x), theme$ink, 15, anchor = "middle"),
      words(left + 120, 290, lines[1], theme$soft, 13, anchor = "middle"), words(left + 120, 308, lines[2], theme$soft, 13, anchor = "middle"))
  }
  most <- panel(10, "At most 3", with, c("The solid dot includes 3,", "so its bar is filled."), 0:8)
  less <- panel(260, "Less than 3", without, c("The open dot leaves 3 out.", sprintf("Its bar was worth %s.", three(stats::dpois(3, 3)))), 0:8)
  curve <- panel(510, "On a curve", norm, c("A single value is a line without", "width. So &lt; gives the same result."), -3:3)
  svg(760, 338, paste(
    "Three graphs. At most 3, for a Poisson distribution with mean 3: a solid dot at 3, the bar at 3 is filled, and the",
    "probability is 0.647. Less than 3: an open dot at 3, the bar at 3 is gray, and the probability is 0.423. The bar at",
    "3 was worth 0.224. On a curve, here the standard normal distribution up to 1, a single value is a line without width,",
    "so less than 1 and at most 1 have the same probability, 0.841."
  ), c(most, less, curve))
}

figures$choosing <- function(theme) {
  column <- function(left, name, question, rows) {
    row <- function(i) {
      top <- 66 + 57 * i
      r <- rows[[i]]
      c(icon(theme, r[[1]], r[[2]], left + 13, left + 59, top + 6, top + 40, if (length(r) > 4) r[[5]]),
        words(left + 74, top + 19, r[[3]], theme$ink, 14, 600), words(left + 74, top + 37, r[[4]], theme$soft, 12.5))
    }
    c(card(theme, left, 62, 244, 72 + 57 * length(rows)),
      path(sprintf("M%s 72a10 10 0 0 1 10 -10h224a10 10 0 0 1 10 10v44h-244z", num(left)), theme$tint),
      words(left + 122, 86, name, theme$ink, 15.5, 700, "middle"), words(left + 122, 105, question, theme$soft, 12.5, anchor = "middle"),
      unlist(lapply(seq_along(rows), row)))
  }
  arrow <- function(x) path(sprintf("M380 34V46H%sV54", num(x)), stroke = theme$leader, width = 1.5)
  body <- c(
    arrow(130), arrow(380), arrow(630), path(paste0("M", c(125, 375, 625), " 53h10l-5 8z", collapse = ""), theme$leader),
    sprintf("<rect x=\"270\" y=\"4\" width=\"220\" height=\"32\" rx=\"16\" fill=\"%s\"/>", theme$fill),
    words(380, 25, "What do you look at?", "#FFFFFF", 15, 600, "middle"),
    column(8, "A count", "0, 1, 2 and so on: bars", list(
      list("binom", list(12, 0.5), "Binomial", "successes in n trials"),
      list("hyper", list(10, 10, 9), "Hypergeometric", "draws without replacement"),
      list("geom", list(0.35), "Geometric", "failures before a success", c(-0.5, 9.5)),
      list("nbinom", list(3, 0.5), "Negative binomial", "failures before r successes", c(-0.5, 11.5)),
      list("pois", list(3), "Poisson", "events in a period")
    )),
    column(258, "A measurement", "any value: a curve", list(
      list("norm", list(0, 1), "Normal", "sums and averages"),
      list("unif", list(0, 1), "Uniform", "all values equally likely", c(-0.15, 1.15)),
      list("exp", list(1), "Exponential", "time until the next event", c(0, 5)),
      list("gamma", list(3, 1), "Gamma", "time until several events"),
      list("beta", list(2, 4), "Beta", "a share between 0 and 1"),
      list("lnorm", list(0, 0.6), "Log-normal", "products, such as incomes", c(0, 5)),
      list("logis", list(0, 1), "Logistic", "like normal, longer tails"),
      list("cauchy", list(0, 1), "Cauchy", "tails too long for a mean", c(-7, 7))
    )),
    column(508, "A test statistic", "computed from data", list(
      list("t", list(4), "Student's t", "means, spread unknown"),
      list("chisq", list(4), "Chi-squared", "variances, count tables"),
      list("f", list(5, 12), "F", "ratios of variances", c(0, 5)),
      list("wilcox", list(5, 5), "Wilcoxon rank sum", "ranks of two groups")
    ))
  )
  svg(760, 598, paste(
    "A guide to all 17 distributions, by what you look at. A count, drawn with bars: binomial for successes in n trials,",
    "hypergeometric for draws without replacement, geometric for failures before a success, negative binomial for failures",
    "before r successes, Poisson for events in a period. A measurement, drawn with a curve: normal for sums and averages,",
    "uniform when all values are equally likely, exponential for the time until the next event, gamma for the time until",
    "several events, beta for a share between 0 and 1, log-normal for products such as incomes, logistic like the normal one",
    "but with longer tails, Cauchy for tails too long for a mean. A test statistic: Student's t for means with unknown",
    "spread, chi-squared for variances and count tables, F for ratios of variances, Wilcoxon for the ranks of two groups."
  ), body)
}

figures$families <- function(theme) {
  column <- c(90, 380, 670)
  row <- c(50, 206, 362, 518)
  node <- function(i, j, name, dist, params, range = NULL) {
    x <- column[i]
    y <- row[j]
    c(card(theme, x - 72, y - 42, 144, 84), icon(theme, dist, params, x - 38, x + 38, y - 31, y + 6, range),
      words(x, y + 29, name, theme$ink, 13.5, 600, "middle"))
  }
  arrow <- function(from, to, label, x, y) {
    way <- (to - from) / sqrt(sum((to - from)^2))
    back <- to - 10 * way
    side <- 5 * c(-way[2], way[1])
    c(path(through(c(from[1], back[1]), c(from[2], back[2])), stroke = theme$leader, width = 1.75),
      path(paste0(through(c(to[1], back[1] + side[1], back[1] - side[1]), c(to[2], back[2] + side[2], back[2] - side[2])), "Z"), theme$leader),
      vapply(seq_along(label), function(i) words(x, y + 16 * (i - 1), label[i], theme$soft, 12.5), ""))
  }
  # From the bottom of a card to the top of the next one, or the other way round.
  down <- function(i, j, label) arrow(c(column[i], row[j] + 43), c(column[i], row[j + 1] - 45), label, column[i] + 12, row[j] + 82 - 8 * (length(label) - 1))
  rise <- function(i, j, label) arrow(c(column[i], row[j] - 43), c(column[i], row[j - 1] + 45), label, column[i] + 12, row[j] - 74 - 8 * (length(label) - 1))
  body <- c(
    node(1, 1, "Hypergeometric", "hyper", list(10, 10, 9)), node(2, 1, "Poisson", "pois", list(3)), node(3, 1, "Student's t", "t", list(3)),
    node(1, 2, "Binomial", "binom", list(12, 0.5)), node(2, 2, "Normal", "norm", list(0, 1)), node(3, 2, "Chi-squared", "chisq", list(4)),
    node(1, 3, "Negative binomial", "nbinom", list(3, 0.5), c(-0.5, 11.5)), node(2, 3, "Gamma", "gamma", list(3, 1)),
    node(3, 3, "F", "f", list(5, 12), c(0, 5)),
    node(1, 4, "Geometric", "geom", list(0.35), c(-0.5, 9.5)), node(2, 4, "Exponential", "exp", list(1), c(0, 5)),
    down(1, 1, c("much more to", "draw from")), down(2, 1, "large mean"), down(3, 2, "ratio of two"),
    rise(1, 4, "add up several"), rise(2, 4, "add up several"), rise(2, 3, "add up many"),
    arrow(c(163, 178), c(306, 84), c("many trials,", "small p"), 252, 146),
    arrow(c(163, 206), c(306, 206), "many trials", 200, 197),
    arrow(c(597, 78), c(454, 172), c("many degrees", "of freedom"), 543, 140),
    arrow(c(453, 206), c(596, 206), c("standardize,", "add up squares"), 480, 181),
    words(598, 500, "Bars: a count.", theme$soft, 13), words(598, 519, "Curve: a measurement", theme$soft, 13), words(598, 538, "or a test statistic.", theme$soft, 13)
  )
  svg(760, 570, paste(
    "A map of how distributions lead to each other. The hypergeometric distribution becomes binomial when there is much more",
    "to draw from. The binomial distribution becomes Poisson with many trials and a small p, and normal with many trials.",
    "The Poisson distribution becomes normal when its mean is large. Student's t becomes normal with many degrees of freedom.",
    "Squares of standard normal values add up to chi-squared, and a ratio of two of those leads to F. Several geometric counts",
    "add up to a negative binomial one. Several exponential times add up to a gamma time, and many of them to a nearly normal one."
  ), body)
}

figures$`continuity-correction` <- function(theme) {
  bars <- visualize.binom(12, size = 20, prob = 0.5, engine = "none")
  normal <- function(v) stats::dnorm(v, 10, sqrt(5))
  range <- c(8.5, 15.5)
  panel <- function(left, stat, name, verdict) {
    curve <- visualize.norm(stat, mu = 10, sd = sqrt(5), engine = "none")
    plain <- bars
    plain$data$region <- FALSE
    plain$stat <- numeric()
    g <- graph(theme, plain, left + 24, left + 341, 66, 226, ticks = 9:15, half = 0.5, range = range, height = 0.185)
    part <- function(to) {
      v <- seq(range[1], to, length.out = 200)
      p <- thin(g$at(v), g$up(normal(v)))
      through(p$x, p$y)
    }
    c(card(theme, left, 10, 365, 338), words(left + 182.5, 41, name, theme$ink, 15.5, 600, "middle"), g$svg,
      path(paste0(part(stat), "V226H", num(g$at(range[1])), "Z"), theme$fill, more = "fill-opacity=\"0.85\""),
      path(part(range[2]), stroke = theme$curve, width = 2),
      # The bar in question.
      path(sprintf("M%s 226V%sH%sV226", num(g$at(11.5)), num(g$up(stats::dbinom(12, 20, 0.5))), num(g$at(12.5))),
           stroke = theme$mark, width = 1.75, more = "stroke-dasharray=\"4 3\""),
      path(sprintf("M%s 226V%s", num(g$at(stat)), num(g$up(normal(stat)))), stroke = theme$mark, width = 3),
      path(sprintf("M%s %sH%s", num(left + 24), num(g$below), num(g$at(stat))), stroke = theme$mark, width = 2.5),
      path(sprintf("M%s %sl10 -5v10z", num(left + 20), num(g$below)), theme$mark),
      sprintf("<circle cx=\"%s\" cy=\"%s\" r=\"6\" fill=\"%s\"/>", num(g$at(stat)), num(g$below), theme$mark),
      words(g$at(stat), g$below + 22, sprintf("stat = %s", stat), theme$ink, 13, 700, "middle"),
      words(left + 182.5, 307, sprintf("Normal curve: %s", three(curve$probability)), theme$ink, 15, 600, "middle"),
      words(left + 182.5, 329, sprintf("%s The bars add up to %s.", verdict, three(bars$probability)), theme$soft, 13, anchor = "middle"))
  }
  svg(760, 358, paste(
    "Two graphs of the same bars of a binomial distribution with 20 trials, with a normal curve over them. Left: the area under",
    "the curve ends at 12, in the middle of the bar at 12, so half of that bar is missing. The curve gives 0.814, but the bars",
    "add up to 0.868. Right: the area ends at 12.5, where the bar ends. The curve gives 0.868, the same as the bars."
  ), c(panel(10, 12, "Half of the bar at 12 is missing", "Too small."), panel(385, 12.5, "The whole bar at 12 counts", "Very close.")))
}

# Files -----------------------------------------------------------------------

for (name in names(figures)) for (mode in names(themes)) {
  file <- file.path("man", "figures", paste0(name, if (mode == "dark") "-dark", ".svg"))
  writeLines(enc2utf8(figures[[name]](themes[[mode]])), file, sep = "", useBytes = TRUE)
}
