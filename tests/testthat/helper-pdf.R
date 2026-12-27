# Runs `code` on a pdf device the way CRAN does, where a character that the
# device cannot encode is an error. Unicode inequalities failed there in 4.4.0.
on_strict_pdf <- function(code, width = 7, height = 7) {
  old <- Sys.getenv("_R_CHECK_MBCS_CONVERSION_FAILURE_", NA)
  Sys.setenv("_R_CHECK_MBCS_CONVERSION_FAILURE_" = "true")
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file, width = width, height = height)
  on.exit({
    grDevices::dev.off()
    unlink(file)
    if (is.na(old)) Sys.unsetenv("_R_CHECK_MBCS_CONVERSION_FAILURE_") else Sys.setenv("_R_CHECK_MBCS_CONVERSION_FAILURE_" = old)
  })
  force(code)
}

draws <- function(label) {
  on_strict_pdf({
    graphics::plot.new()
    graphics::text(0.5, 0.5, label)
  })
}

# The content of a pdf page, without the dates in the file.
pdf_page <- function(draw, width, height) {
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file))
  grDevices::pdf(file, width, height, compress = FALSE)
  draw()
  grDevices::dev.off()
  grep("Date", readLines(file, warn = FALSE), invert = TRUE, value = TRUE, useBytes = TRUE)
}
