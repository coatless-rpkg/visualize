# The text that goes with a graph. `x` is a result from the package.

# "P(Z <= 1.96) = 0.975" holds the region and its value.
split_statement <- function(x) {
  text <- x$plot$labels$statement$text
  end <- max(gregexpr(")", text, fixed = TRUE)[[1]])
  list(region = substr(text, 1, end), value = trimws(substring(text, end + 1)))
}

typeset <- function(text) gsub(">=", "≥", gsub("<=", "≤", text, fixed = TRUE), fixed = TRUE)

region_text <- function(x) typeset(split_statement(x)$region)

value_label <- function(value) if (value == "is about 0") "≈ 0" else sub("^= ", "", value)
value_text <- function(x) value_label(split_statement(x)$value)

# "97.5% of all values are at most 1.96."
in_words <- function(x) {
  s <- vapply(x$stat, format, "", digits = 9)
  below <- function(i) paste(if (x$strict[i]) "below" else "at most", s[i])
  above <- function(i) paste(if (x$strict[i]) "above" else "at least", s[i])
  where <- switch(x$section,
    lower = below(1),
    upper = above(1),
    tails = paste(below(1), "or", above(2)),
    bounded = if (s[1] == s[2] && !any(x$strict)) {
      paste("exactly", s[1])
    } else if (x$type == "continuous") {
      paste("between", s[1], "and", s[2])
    } else {
      paste(above(1), "and", below(2))
    }
  )

  value <- split_statement(x)$value
  share <- if (value == "= 1") {
    "All"
  } else if (value == "= 0") {
    "No"
  } else if (value == "> 0.999") {
    "More than 99.9% of all"
  } else if (x$probability < 1e-4) {
    "Less than 0.01% of all"
  } else {
    paste0(format(signif(100 * x$probability, 3), scientific = FALSE), "% of all")
  }
  paste0(share, " values are ", where, ".")
}

# The mean and the variance, as printed below the graph.
moments_text <- function(x) {
  parts <- strsplit(x$plot$labels$moments$text, ", ", fixed = TRUE)[[1]]
  stats::setNames(sub("^(mean|variance) (= )?", "", parts), c("mean", "variance"))
}

# Describes a graph to people who cannot see it.
alt_text <- function(x) {
  labels <- x$plot$labels
  parts <- if (inherits(x, "visualize")) {
    c(labels$title$text, labels$statement$text, labels$moments$text)
  } else {
    c(labels$title$text, labels$region$text, vapply(labels$legend, `[[`, "", "text"))
  }
  paste0(typeset(paste(parts, collapse = ". ")), ".")
}
