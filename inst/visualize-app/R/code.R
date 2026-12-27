# The R code that draws what the app shows.

# Numbers the way people type them: 0.3 and not 0.30000000000000004, 100000
# and not 1e+05.
number_code <- function(x) {
  text <- vapply(x, function(value) {
    size <- abs(value)
    format(value, digits = 15, scientific = size >= 1e15 || (size > 0 && size < 1e-5))
  }, "")
  vector_code(text)
}

vector_code <- function(text) if (length(text) == 1) text else paste0("c(", paste(text, collapse = ", "), ")")

arguments_code <- function(params) paste(names(params), "=", vapply(params, number_code, ""), collapse = ", ")

# `strict` is left out as long as nothing is strict.
region_code <- function(x) {
  strict <- if (any(x$strict)) paste0(", strict = ", vector_code(as.character(x$strict)))
  list(
    stat = paste("stat =", number_code(x$stat)),
    section = paste0("section = \"", x$section, "\"", strict)
  )
}

explore_code <- function(dist, x) {
  region <- region_code(x)
  # Continuous distributions have no use for `strict`, nor an argument for it.
  if (x$type == "continuous") region <- region_code(replace(x, "strict", FALSE))
  paste0("library(visualize)\n\nvisualize.", dist, "(", region$stat, ", ",
         arguments_code(x$params), ", ", region$section, ")")
}

# `shown` holds the name and the parameters of each distribution. `colors` is
# only given when they differ from the ones the package picks.
compare_code <- function(shown, x, colors = NULL) {
  lines <- vapply(shown, function(one) {
    paste0("distribution(\"", one$dist, "\", ", arguments_code(one$params), ")")
  }, "")
  if (!is.null(x$stat)) lines <- c(lines, paste(unlist(region_code(x)), collapse = ", "))
  if (!is.null(colors)) lines <- c(lines, paste("colors =", vector_code(paste0("\"", colors, "\""))))
  paste0("library(visualize)\n\nvisualize.compare(\n  ", paste(lines, collapse = ",\n  "), "\n)")
}
