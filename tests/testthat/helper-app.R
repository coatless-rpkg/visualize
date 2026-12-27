skip_without_app <- function() {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
}

# The app's own functions, as its R files define them.
load_app <- function() {
  app <- new.env(parent = globalenv())
  files <- list.files(system.file("visualize-app", "R", package = "visualize"), full.names = TRUE)
  for (file in files) sys.source(file, envir = app)
  app
}

# Test sessions drop the numbers that the app sends to its boxes. After this,
# `moved()` returns them, by the name of the box.
note_moves <- function(session) {
  moved <- list()
  unlockBinding("sendInputMessage", session)
  session$sendInputMessage <- function(inputId, message) moved[[inputId]] <<- message$value
  function() moved
}
