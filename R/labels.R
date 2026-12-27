# Numbers, symbols and statements. Each label comes as plotmath for the plot
# and as plain text for the console. Plotmath matters: CRAN draws on a pdf
# device that rejects Unicode inequalities and Greek letters.

# Numbers ---------------------------------------------------------------------

# Rounds to `digits` significant digits, but never rounds a digit that sits in
# front of the decimal point, so 1234.56 becomes 1235 and not 1230. Without
# `digits`, numbers that somebody typed are shown in full, and computed ones
# such as sqrt(5) with four digits. Nine digits hold cents up to ten million.
number_text <- function(x, digits = NULL) {
  if (is.null(digits)) digits <- if (isTRUE(all.equal(signif(x, 9), x, tolerance = 1e-12))) 9 else 4
  size <- abs(x)
  scientific <- size > 0 && (size < 1e-4 || size >= 1e7)
  if (!scientific) digits <- max(digits, floor(log10(size)) + 1)
  format(signif(x, digits), scientific = scientific, digits = 15)
}

number_math <- function(x, digits = NULL) {
  parts <- strsplit(number_text(abs(x), digits), "e", fixed = TRUE)[[1]]
  out <- parts[1]
  if (length(parts) == 2) {
    power <- as.numeric(parts[2])
    power <- bquote(10^.(if (power < 0) call("-", -power) else power))
    out <- if (out == "1") power else bquote(.(out) %*% .(power))
  }
  if (x < 0) call("-", out) else out
}

# Symbols ---------------------------------------------------------------------

# "mu" becomes the Greek letter and "X" an italic letter. Text that is not
# valid plotmath is used as it is.
symbol_math <- function(symbol) {
  math <- tryCatch(str2lang(symbol), error = function(e) symbol)
  if (is.name(math) && nchar(symbol) == 1) bquote(italic(.(math))) else math
}

variable_of <- function(dist, params) {
  if (is.function(dist$variable)) dist$variable(params) else dist$variable
}

# Statements ------------------------------------------------------------------

# The events in a probability statement, as lists of terms and comparisons
# such as 4, "<", X, "<=", 6. `number` and `variable` decide how they look.
events <- function(stat, section, strict, variable, number) {
  less <- ifelse(strict, "<", "<=")
  more <- ifelse(strict, ">", ">=")
  s <- lapply(stat, number)
  switch(section,
    lower = list(list(variable, less[1], s[[1]])),
    upper = list(list(variable, more[1], s[[1]])),
    bounded = if (one_value(stat, strict)) {
      list(list(variable, "==", s[[1]]))
    } else {
      list(list(s[[1]], less[1], variable, less[2], s[[2]]))
    },
    tails = list(list(variable, less[1], s[[1]]), list(variable, more[2], s[[2]]))
  )
}

# From 3 to 3 is exactly 3.
one_value <- function(stat, strict) stat[1] == stat[2] && !any(strict)

event_math <- function(terms) {
  math <- terms[[1]]
  for (i in seq(2, length(terms), by = 2)) math <- call(terms[[i]], math, terms[[i + 1]])
  math
}

event_text <- function(terms) paste(sub("==", "=", terms, fixed = TRUE), collapse = " ")

# The region that covers everything `section` leaves out.
opposite <- c(lower = "upper", upper = "lower", bounded = "tails", tails = "bounded")

# The probability statement without its value, as in P(X <= 2). Two tails are
# added up, unless they share a value: P(X <= 2 or X >= 2).
region_label <- function(dist, params, stat, section, strict) {
  variable <- variable_of(dist, params)
  math <- lapply(events(stat, section, strict, symbol_math(variable), number_math), event_math)
  text <- vapply(events(stat, section, strict, variable, number_text), event_text, "")
  if (section == "tails" && one_value(stat, strict)) {
    math <- list(bquote(paste(.(math[[1]]), " or ", .(math[[2]]))))
    text <- paste(text, collapse = " or ")
  }
  list(
    math = Reduce(function(a, b) call("+", a, b), lapply(math, function(event) bquote(paste("P(", .(event), ")")))),
    text = paste0("P(", text, ")", collapse = " + ")
  )
}

# How a probability compares to the number shown for it. `= 1` and `= 0` are
# kept for events that are certain or impossible. Others only round to those
# numbers.
probability_value <- function(dist, params, stat, section, strict) {
  p <- region_probability(dist, params, stat, section, strict)
  if (signif(p, 3) == 1 && can_happen(dist, params, stat, opposite[[section]], !strict)) {
    return(list(relation = ">", math = "0.999", text = "> 0.999"))
  }
  if (p == 0 && can_happen(dist, params, stat, section, strict)) {
    return(list(relation = "%~~%", math = "0", text = "is about 0"))
  }
  list(relation = "==", math = number_math(p, 3), text = paste("=", number_text(p, 3)))
}

# The probability statement with its value.
statement <- function(dist, params, stat, section, strict) {
  region <- region_label(dist, params, stat, section, strict)
  value <- probability_value(dist, params, stat, section, strict)
  list(math = call(value$relation, region$math, value$math), text = paste(region$text, value$text))
}

# Titles ----------------------------------------------------------------------

params_label <- function(dist, params) {
  symbols <- lapply(dist$varsymbols, symbol_math)
  values <- Map(function(symbol, value) call("==", symbol, number_math(value)), symbols, params)
  arguments <- if (is.null(names(params))) dist$varsymbols else names(params)
  list(
    math = as.call(c(quote(list), unname(values))),
    text = paste(arguments, "=", vapply(params, number_text, ""), collapse = ", ")
  )
}

title_label <- function(dist, params) {
  values <- params_label(dist, params)
  list(
    math = bquote(bold(.(dist$name)) * ",  " * .(values$math)),
    text = paste0(dist$name, ", ", values$text)
  )
}

moments_label <- function(mean, variance, params = NULL) {
  # The values from 2026 to 2027 have a mean of 2026.5 and not of 2026, so a
  # narrow distribution calls for more than four digits. A mean or variance
  # that is a parameter reads like the one in the title.
  narrow <- ceiling(log10(abs(mean) / sqrt(variance))) + 2
  digits <- function(value, enough) if (value %in% params) NULL else enough
  mean_digits <- digits(mean, min(9, max(4, narrow, na.rm = TRUE)))
  variance_digits <- digits(variance, 4)
  math <- function(symbol, value, digits) {
    if (is.nan(value)) return(call("~", symbol, "undefined"))
    call("==", symbol, if (is.finite(value)) number_math(value, digits) else quote(infinity))
  }
  text <- function(name, value, digits) {
    if (is.nan(value)) return(paste(name, "undefined"))
    paste(name, "=", if (is.finite(value)) number_text(value, digits) else "infinity")
  }
  list(
    math = bquote(list(.(math(quote(mu), mean, mean_digits)), ~~.(math(quote(sigma^2), variance, variance_digits)))),
    text = paste0(text("mean", mean, mean_digits), ", ", text("variance", variance, variance_digits))
  )
}
