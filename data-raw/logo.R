# Draws the hex logo in a light and a dark version, each still and animated, and
# the icons of the website and of the app.
#
# The dots of the two i's are the marks of the package: the open one leaves its
# value out, the solid one includes it, and the area between them is filled.
#
# Run it from the folder of the package. The icons need the package rsvg:
#   Rscript data-raw/logo.R

themes <- list(
  light = list(
    rim = "#13294B", inside = c("#FFFFFF", "#DFE8F5"), ink = "#13294B", curve = "#13294B",
    area = c("#2B62AE", "#13294B"), mark = "#FF5F05", hole = "#F4F7FC"
  ),
  dark = list(
    rim = "#FF6B18", inside = c("#1D3A69", "#0A1529"), ink = "#FFFFFF", curve = "#9CC4F5",
    area = c("#7DB4F5", "#2F6DB5"), mark = "#FF7A2E", hole = "#132645"
  )
)

# The word in Nunito Black, as outlines, so that nobody needs the font. It is
# licensed under the SIL Open Font License: https://github.com/googlefonts/nunito.
# The i has no dot, and the l is a little shorter to stay below the axis.
outlines <- c(
  v = "M29.2 1Q25.4 1 22.7 -0.9Q20.1 -2.8 18.4 -6.6L2.9 -41.9Q1.6 -45.1 2.1 -48Q2.5 -50.8 4.8 -52.4Q7.1 -54.1 11.2 -54.1Q14.7 -54.1 16.8 -52.5Q18.9 -51 20.6 -46.4L31.5 -18.4H27.9L39.3 -46.5Q41 -51 43.2 -52.5Q45.4 -54.1 49.1 -54.1Q52.4 -54.1 54.4 -52.4Q56.4 -50.8 56.8 -48Q57.2 -45.1 55.7 -41.9L40 -6.5Q38.3 -2.7 35.7 -0.9Q33 1 29.2 1Z",
  i = "M15.1 1Q10.6 1 8.1 -1.7Q5.6 -4.4 5.6 -9.5V-43.6Q5.6 -48.7 8.1 -51.4Q10.6 -54.1 15.1 -54.1Q19.8 -54.1 22.3 -51.4Q24.8 -48.7 24.8 -43.6V-9.5Q24.8 -4.4 22.4 -1.7Q19.9 1 15.1 1Z",
  s = "M26.8 1.2Q22 1.2 17.1 0.5Q12.2 -0.2 8.2 -2.1Q5.5 -3.1 4.4 -5Q3.2 -6.8 3.3 -8.9Q3.3 -10.9 4.5 -12.6Q5.6 -14.3 7.5 -15Q9.4 -15.7 11.8 -14.8Q16.3 -13.2 19.9 -12.5Q23.5 -11.8 26.9 -11.8Q30.9 -11.8 32.6 -12.9Q34.3 -14 34.3 -15.9Q34.3 -17.5 33.2 -18.4Q32.1 -19.2 30 -19.5L18 -21.5Q11.3 -22.7 7.7 -26.4Q4 -30.1 4 -36.2Q4 -41.8 7.2 -45.8Q10.4 -49.9 15.9 -52.1Q21.5 -54.3 28.7 -54.3Q33.6 -54.3 37.6 -53.6Q41.6 -52.9 45.4 -51.1Q47.7 -50.1 48.7 -48.3Q49.7 -46.4 49.5 -44.4Q49.2 -42.4 48.1 -40.8Q47 -39.1 45 -38.5Q43.1 -37.9 40.5 -38.8Q36.9 -40.2 34.2 -40.8Q31.4 -41.5 29.1 -41.5Q24.6 -41.5 22.8 -40.3Q21 -39.1 21 -37.3Q21 -35.9 21.9 -34.9Q22.9 -34 24.9 -33.7L36.9 -31.6Q43.8 -30.6 47.6 -26.9Q51.3 -23.3 51.3 -17.2Q51.3 -8.4 44.6 -3.6Q37.9 1.2 26.8 1.2Z",
  u = "M25.5 1.2Q18.6 1.2 14.1 -1.4Q9.7 -3.9 7.5 -9Q5.3 -14 5.3 -21.8V-44.5Q5.3 -49.2 7.8 -51.7Q10.3 -54.1 14.9 -54.1Q19.5 -54.1 22 -51.7Q24.5 -49.2 24.5 -44.5V-21.3Q24.5 -17.4 26.1 -15.4Q27.8 -13.5 31.2 -13.5Q35.1 -13.5 37.6 -16.3Q40.1 -19.1 40.1 -23.8V-44.5Q40.1 -49.2 42.6 -51.7Q45 -54.1 49.7 -54.1Q54.3 -54.1 56.8 -51.7Q59.3 -49.2 59.3 -44.5V-8.7Q59.3 1 50 1Q45.5 1 43 -1.5Q40.5 -4 40.5 -8.7V-15L42.2 -9.7Q39.9 -4.4 35.6 -1.6Q31.3 1.2 25.5 1.2Z",
  a = "M24.1 1.2Q17.9 1.2 13.2 -1.1Q8.5 -3.3 5.9 -7.3Q3.2 -11.2 3.2 -16.3Q3.2 -22.1 6.3 -25.5Q9.3 -28.8 16 -30.3Q22.7 -31.8 33.8 -31.8H39.7V-22.7H33.8Q29.6 -22.7 26.8 -22.1Q24.1 -21.5 22.8 -20.2Q21.5 -19 21.5 -17.1Q21.5 -14.6 23.3 -13Q25.1 -11.3 28.4 -11.3Q31.1 -11.3 33.2 -12.5Q35.3 -13.7 36.6 -15.8Q37.9 -17.9 37.9 -20.7V-33.3Q37.9 -37.2 35.9 -38.8Q33.9 -40.4 29.1 -40.4Q26.5 -40.4 23.2 -39.8Q20 -39.2 16 -37.7Q13.1 -36.6 11 -37.4Q9 -38.1 7.8 -40Q6.7 -41.8 6.8 -44Q6.8 -46.1 8.2 -48.1Q9.5 -50 12.3 -51.1Q17.5 -53 21.9 -53.7Q26.2 -54.3 29.9 -54.3Q38.8 -54.3 44.5 -51.8Q50.3 -49.2 53.2 -44Q56.1 -38.8 56.1 -30.6V-8.7Q56.1 -4 53.8 -1.5Q51.5 1 47.2 1Q42.8 1 40.4 -1.5Q38.1 -4 38.1 -8.7V-11.6L38.8 -10Q38.2 -6.6 36.3 -4.1Q34.3 -1.6 31.2 -0.2Q28.1 1.2 24.1 1.2Z",
  l = "M25.8 1.2Q15.4 1.2 10.5 -4.4Q5.6 -9.9 5.6 -21.2V-57.4Q5.6 -62.1 8.1 -64.6Q10.6 -67.1 15.1 -67.1Q19.8 -67.1 22.3 -64.6Q24.8 -62.1 24.8 -57.4V-21.8Q24.8 -17.8 26.4 -16Q28 -14.1 30.5 -14.1Q31.2 -14.1 32 -14.3Q32.8 -14.5 33.8 -14.6Q35.6 -14.6 36.6 -13.2Q37.5 -11.8 37.5 -7.5Q37.5 -3.7 36 -1.8Q34.5 0.1 31.3 0.6Q30.5 0.8 28.8 1Q27.2 1.2 25.8 1.2Z",
  z = "M11.4 -0Q8.5 -0 6.7 -1.5Q4.9 -2.9 4.2 -5.2Q3.6 -7.5 4.3 -10.1Q5 -12.7 7 -15L32.1 -43.3V-39H10.7Q7.2 -39 5.4 -40.8Q3.6 -42.7 3.6 -46.1Q3.6 -49.6 5.4 -51.4Q7.2 -53.1 10.7 -53.1H41.3Q44.5 -53.1 46.5 -51.7Q48.6 -50.2 49.3 -48Q50 -45.7 49.4 -43.1Q48.7 -40.5 46.7 -38.2L21 -9.2V-14.1H44Q51.2 -14.1 51.2 -7.1Q51.2 -3.7 49.4 -1.8Q47.5 -0 44 -0Z",
  e = "M34.6 1.2Q24.8 1.2 17.8 -2.2Q10.7 -5.6 6.9 -11.9Q3.1 -18.1 3.1 -26.7Q3.1 -34.9 6.8 -41.1Q10.4 -47.3 16.7 -50.8Q23 -54.3 31.1 -54.3Q37 -54.3 41.9 -52.4Q46.8 -50.5 50.2 -46.9Q53.7 -43.3 55.5 -38.2Q57.2 -33.2 57.2 -26.9Q57.2 -24.7 56.1 -23.7Q54.9 -22.7 52.3 -22.7H19.2V-31.8H43.2L41.5 -30.3Q41.5 -34.3 40.4 -36.8Q39.3 -39.3 37.2 -40.6Q35.1 -41.9 32 -41.9Q28.6 -41.9 26.2 -40.3Q23.8 -38.8 22.5 -35.7Q21.2 -32.7 21.2 -28.2V-27.2Q21.2 -19.5 24.6 -16.3Q28 -13 35.1 -13Q37.5 -13 40.6 -13.6Q43.6 -14.1 46.4 -15.2Q49.2 -16.3 51.3 -15.6Q53.4 -14.9 54.5 -13.2Q55.6 -11.6 55.7 -9.4Q55.8 -7.3 54.8 -5.3Q53.7 -3.3 51.2 -2.3Q47.4 -0.5 43.1 0.3Q38.9 1.2 34.6 1.2Z"
)
starts <- c(v = 77.8, i = 135.8, s = 165.5, u = 218.5, a = 282.8, l = 343.5, i = 380.5, z = 410.2, e = 462.2)
baseline <- 526
# The middle of each i is where its dot goes.
dots <- unname(starts[names(starts) == "i"]) + 15.2

# Pieces ----------------------------------------------------------------------

num <- function(x) formatC(round(x, 1) + 0, format = "f", digits = 1, drop0trailing = TRUE)

# A normal curve that stands on `axis`, reaches up to `top`, and runs from
# `ends[1]` to `ends[2]`.
bell <- function(center, spread, axis, top, ends) {
  y <- function(x) axis - (axis - top) * stats::dnorm(x, center, spread) / stats::dnorm(0, 0, spread)
  # Cubic pieces that have the slope of the curve where they meet.
  x <- seq(ends[1], ends[2], length.out = 21)
  slope <- (axis - y(x)) * (x - center) / spread^2
  third <- diff(x[1:2]) / 3
  from <- 1:20
  to <- 2:21
  pieces <- paste0("C", num(x[from] + third), " ", num(y(x)[from] + third * slope[from]), " ",
                   num(x[to] - third), " ", num(y(x)[to] - third * slope[to]), " ", num(x[to]), " ", num(y(x)[to]))
  line <- paste0("M", num(x[1]), " ", num(y(x[1])), paste(pieces, collapse = ""))
  base <- sprintf("M%s %sH%s", num(ends[1]), num(axis), num(ends[2]))
  list(line = line, base = base, area = sprintf("%sV%sH%sZ", line, num(axis), num(ends[1])))
}

stroke <- function(d, color, width, more = "") {
  sprintf("<path d=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"%s\" stroke-linecap=\"round\"%s/>", d, color, width, more)
}

gradient <- function(kind, id, colors, place) {
  sprintf("<%sGradient id=\"%s\" %s><stop offset=\"0\" stop-color=\"%s\"/><stop offset=\"1\" stop-color=\"%s\"/></%sGradient>",
          kind, id, place, colors[1], colors[2], kind)
}

clip <- function(id, shape) sprintf("<clipPath id=\"%s\">%s</clipPath>", id, shape)
half <- function(x) sprintf("<rect x=\"%s\" y=\"0\" width=\"1200\" height=\"692\"/>", num(x))

# The logo --------------------------------------------------------------------

# The animation shows the regions of the package. Each edge of the area takes its
# dot along. The left one slides under the rim, so the area fills the lower tail.
# Then both edges move to the right, so it fills the upper tail, and in the end
# the dots come back to their i's.
#
# An edge is a window that moves, with a picture inside that stays where it is.
# People who asked their system for less motion get the still logo.
motion <- function(id) {
  shift <- function(edge, rest, lower, upper) {
    keys <- function(sign) {
      step <- function(to) if (to == rest) "none" else sprintf("translateX(%spx)", num(sign * (to - rest)))
      sprintf("0%%,30%%{transform:none}40%%,55%%{transform:%s}67%%,82%%{transform:%s}94%%,100%%{transform:none}",
              step(lower), step(upper))
    }
    sprintf(".%1$s%2$s{animation-name:%1$s%2$s}@keyframes %1$s%2$s{%3$s}.%1$s%2$s-still{animation-name:%1$s%2$s-still}@keyframes %1$s%2$s-still{%4$s}",
            id, edge, keys(1), keys(-1))
  }
  # Behind the rim, at 0 and 600, a dot is out of sight.
  paste0(
    "<style>@media (prefers-reduced-motion:no-preference){",
    paste0(".", id, c("from", "from-still", "to", "to-still"), collapse = ","), "{animation:12s cubic-bezier(.6,0,.3,1) infinite}",
    shift("from", rest = dots[1], lower = 0, upper = dots[2]), shift("to", rest = dots[2], lower = dots[2], upper = 600),
    "}</style>"
  )
}

logo <- function(mode, animated) {
  theme <- themes[[mode]]
  id <- paste0("vz-", mode, if (animated) "-moving", "-")
  class <- function(name) sprintf(" class=\"%s%s\"", id, name)
  use <- function(name) sprintf("url(#%s%s)", id, name)
  hexagon <- "M300 28.3L575.1 187.1V504.9L300 663.7L24.9 504.9V187.1Z"
  axis <- 434
  curve <- bell(300, 88, axis, 144, c(20, 580))
  # Shows the part of a picture between the two edges of the area.
  between <- function(kind, picture) {
    for (edge in c("to", "from")) {
      picture <- sprintf("<g%s clip-path=\"%s\"><g%s>%s</g></g>", class(edge), use(paste0(edge, "-", kind)),
                         class(paste0(edge, "-still")), picture)
    }
    picture
  }
  cut <- function(name, x) stroke(sprintf("M%s 0V%s", num(x), axis), theme$mark, 11, class(name))
  dot <- function(name, x, fill) {
    sprintf("<circle%s cx=\"%s\" cy=\"%s\" r=\"14\" fill=\"%s\" stroke=\"%s\" stroke-width=\"11\"/>", class(name), num(x), axis, fill, theme$mark)
  }
  paste0(
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 600 692\" width=\"600\" height=\"692\" role=\"img\" aria-label=\"",
    "The visualize logo: a bell curve above the word visualize. The dots of its two i's mark where the filled area begins and ends.\"><defs>",
    gradient("radial", paste0(id, "inside"), theme$inside, "cx=\".5\" cy=\".42\" r=\".7\""),
    gradient("linear", paste0(id, "area"), theme$area, "x1=\"0\" y1=\"0\" x2=\"0\" y2=\"1\""),
    clip(paste0(id, "hexagon"), sprintf("<path d=\"%s\"/>", hexagon)), clip(paste0(id, "below"), sprintf("<path d=\"%s\"/>", curve$area)),
    # The area ends in the middle of the cut lines, and its outline at their far side.
    clip(paste0(id, "from-area"), half(dots[1])), clip(paste0(id, "to-area"), half(dots[2] - 1200)),
    clip(paste0(id, "from-outline"), half(dots[1] - 5.5)), clip(paste0(id, "to-outline"), half(dots[2] + 5.5 - 1200)), "</defs>",
    if (animated) motion(id),
    sprintf("<path d=\"M300 8L592.7 177V515L300 684L7.3 515V177Z\" fill=\"%1$s\" stroke=\"%1$s\" stroke-width=\"10\" stroke-linejoin=\"round\"/>", theme$rim),
    sprintf("<path d=\"%s\" fill=\"%s\"/><g clip-path=\"%s\">", hexagon, use("inside"), use("hexagon")),
    stroke(curve$line, theme$curve, 10), stroke(curve$base, theme$curve, 7),
    between("area", sprintf("<path d=\"%s\" fill=\"%s\"/>", curve$area, use("area"))),
    between("outline", stroke(paste0(curve$line, curve$base), theme$mark, 11)),
    sprintf("<g clip-path=\"%s\">%s%s</g>", use("below"), cut("from", dots[1]), cut("to", dots[2])),
    dot("from", dots[1], theme$hole), dot("to", dots[2], theme$mark), "</g>",
    sprintf("<g fill=\"%s\">", theme$ink),
    paste0("<path transform=\"translate(", num(starts), " ", baseline, ")\" d=\"", outlines[names(starts)], "\"/>", collapse = ""),
    "</g></svg>"
  )
}

save_svg <- function(svg, file) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  writeLines(svg, file, useBytes = TRUE)
}

for (mode in names(themes)) for (animated in c(FALSE, TRUE)) {
  save_svg(logo(mode, animated), sprintf("man/figures/logo-visualize-%s%s.svg", mode, if (animated) "-animated" else ""))
}

# The icon --------------------------------------------------------------------

# The same picture for browser tabs: without the word, and with fewer and bolder
# lines. `margin` is the space around the hexagon and `background` its color.
icon <- function(margin = 0, background = NULL) {
  theme <- themes$dark
  hexagon <- function(radius) {
    x <- 300 + radius * cos(pi / 6) * c(0, 1, 1, 0, -1, -1)
    y <- 346 + radius * c(-1, -0.5, 0.5, 1, 0.5, -0.5)
    paste0("M", paste(num(x), num(y), collapse = "L"), "Z")
  }
  axis <- 478
  from <- 160
  to <- 440
  curve <- bell(300, 104, axis, 140, c(20, 580))
  area <- bell(300, 104, axis, 140, c(from, to))$area
  size <- 692 + 2 * margin
  square <- sprintf("x=\"%s\" y=\"%s\" width=\"%s\" height=\"%s\"", 300 - size / 2, 346 - size / 2, size, size)
  paste0(
    sprintf("<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"%s %s %s %s\"><defs>", 300 - size / 2, 346 - size / 2, size, size),
    gradient("linear", "area", c("#FFFFFF", "#CFE0F8"), "x1=\"0\" y1=\"0\" x2=\"0\" y2=\"1\""),
    clip("inside", sprintf("<path d=\"%s\"/>", hexagon(288))), "</defs>",
    if (!is.null(background)) sprintf("<rect %s fill=\"%s\"/>", square, background),
    sprintf("<path d=\"%s\" fill=\"%s\"/><path d=\"%s\" fill=\"%s\"/>", hexagon(346), theme$rim, hexagon(288), themes$light$rim),
    "<g clip-path=\"url(#inside)\">", stroke(curve$line, theme$curve, 24), stroke(curve$base, theme$curve, 21),
    sprintf("<path d=\"%s\" fill=\"url(#area)\"/>", area), stroke(sprintf("M%s %sH%s", from, axis, to), theme$mark, 30),
    sprintf("<circle cx=\"%s\" cy=\"%s\" r=\"36\" fill=\"%s\" stroke=\"%s\" stroke-width=\"30\"/>", from, axis, themes$light$rim, theme$mark),
    sprintf("<circle cx=\"%s\" cy=\"%s\" r=\"51\" fill=\"%s\"/></g></svg>", to, axis, theme$mark)
  )
}

png <- function(svg, size, file = NULL) rsvg::rsvg_png(charToRaw(svg), file, width = size, height = size)

# An ICO file is a table of sizes and places, followed by the pictures as PNG.
save_ico <- function(svg, sizes, file) {
  pictures <- lapply(sizes, function(size) png(svg, size))
  int <- function(x, bytes) writeBin(as.integer(x), raw(), size = bytes, endian = "little")
  places <- 6 + 16 * length(sizes) + cumsum(c(0, lengths(pictures)))
  table <- lapply(seq_along(sizes), function(i) {
    c(int(c(sizes[i], sizes[i], 0, 0), 1), int(c(1, 32), 2), int(c(length(pictures[[i]]), places[i]), 4))
  })
  writeBin(c(int(c(0, 1, length(sizes)), 2), unlist(table), unlist(pictures)), file)
}

save_svg(icon(), "inst/visualize-app/www/icon.svg")

# These are the files that pkgdown links on every page.
save_svg(icon(), "pkgdown/favicon/favicon.svg")
png(icon(), 96, "pkgdown/favicon/favicon-96x96.png")
save_ico(icon(), c(16, 32, 48), "pkgdown/favicon/favicon.ico")
# Phones cut the corners off and fill what is see-through with black.
png(icon(margin = 70, background = themes$light$rim), 180, "pkgdown/favicon/apple-touch-icon.png")
writeLines(c(
  "{",
  "  \"name\": \"visualize\",",
  "  \"icons\": [{ \"src\": \"favicon.svg\", \"sizes\": \"any\", \"type\": \"image/svg+xml\" }],",
  sprintf("  \"theme_color\": \"%s\",", themes$light$rim),
  "  \"background_color\": \"#FFFFFF\"",
  "}"
), "pkgdown/favicon/site.webmanifest")
