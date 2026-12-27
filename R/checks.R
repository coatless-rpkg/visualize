# Checks that more than one file needs.

need <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
}

need_positive <- function(value, name) {
  need(value > 0, sprintf("`%s` must be greater than 0.", name))
}

need_whole <- function(value, name, from) {
  need(value >= from && abs(value - round(value)) < 1e-7,
       sprintf("`%s` must be a whole number, %d or larger.", name, from))
}

# Suggested packages ----------------------------------------------------------

# A function of its own, so tests can pretend that a package is missing.
has_package <- function(pkg) requireNamespace(pkg, quietly = TRUE)

need_packages <- function(pkgs, what) {
  absent <- pkgs[!vapply(pkgs, has_package, NA)]
  if (length(absent) == 0) return(invisible())
  quoted <- paste0("\"", absent, "\"", collapse = ", ")
  several <- length(absent) > 1
  stop(sprintf(
    "%s needs the %s package%s. Install %s with install.packages(%s).", what,
    paste(absent, collapse = " and "), if (several) "s" else "",
    if (several) "them" else "it", if (several) paste0("c(", quoted, ")") else quoted
  ), call. = FALSE)
}
