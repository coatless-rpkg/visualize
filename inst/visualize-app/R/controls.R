# What each parameter means, and the values its slider covers. The number box
# next to a slider accepts any value, and the slider makes room for it unless
# the range is all there is.
control <- function(label, min, max, step, all = FALSE) list(label = label, min = min, max = max, step = step, all = all)

controls <- list(
  beta = list(
    alpha = control("First shape (α)", 0.1, 10, 0.1),
    beta = control("Second shape (β)", 0.1, 10, 0.1)
  ),
  cauchy = list(
    location = control("Location", -10, 10, 0.1),
    scale = control("Scale", 0.1, 10, 0.1)
  ),
  chisq = list(df = control("Degrees of freedom", 1, 30, 1)),
  exp = list(theta = control("Rate (θ)", 0.1, 5, 0.1)),
  f = list(
    df1 = control("Degrees of freedom, numerator", 1, 30, 1),
    df2 = control("Degrees of freedom, denominator", 1, 30, 1)
  ),
  gamma = list(
    alpha = control("Shape (α)", 0.1, 10, 0.1),
    theta = control("Rate (θ)", 0.1, 5, 0.1)
  ),
  lnorm = list(
    meanlog = control("Mean of the logarithm (μ)", -2, 5, 0.1),
    sdlog = control("Standard deviation of the logarithm (σ)", 0.1, 2, 0.1)
  ),
  logis = list(
    location = control("Location", -10, 10, 0.1),
    scale = control("Scale", 0.1, 10, 0.1)
  ),
  norm = list(
    mu = control("Mean (μ)", -10, 10, 0.1),
    sd = control("Standard deviation (σ)", 0.1, 10, 0.1)
  ),
  t = list(df = control("Degrees of freedom", 1, 30, 1)),
  unif = list(
    a = control("Smallest value (a)", -10, 10, 0.1),
    b = control("Largest value (b)", -10, 10, 0.1)
  ),
  binom = list(
    size = control("Number of trials (n)", 1, 100, 1),
    prob = control("Chance of success (p)", 0, 1, 0.01, all = TRUE)
  ),
  geom = list(prob = control("Chance of success (p)", 0.01, 1, 0.01, all = TRUE)),
  hyper = list(
    m = control("White balls (m)", 0, 50, 1),
    n = control("Black balls (n)", 0, 50, 1),
    k = control("Balls drawn (k)", 0, 50, 1)
  ),
  nbinom = list(
    size = control("Number of successes (r)", 1, 50, 1),
    prob = control("Chance of success (p)", 0.01, 1, 0.01, all = TRUE)
  ),
  pois = list(lambda = control("Mean (λ)", 0.1, 50, 0.1)),
  wilcox = list(
    m = control("Size of the first sample (m)", 1, 30, 1),
    n = control("Size of the second sample (n)", 1, 30, 1)
  )
)

# A number box with a slider below it. The box holds the value, and the slider
# only moves the number in it. See www/app.js.
number_slider <- function(id, label, value, min, max, step, grows = FALSE) {
  if (grows && isTRUE(value >= max)) max <- 2 * value
  if (grows && isTRUE(value <= min && value < 0)) min <- 2 * value
  div(
    class = "number-slider",
    numericInput(id, label, value, step = step),
    tags$input(type = "range", class = "form-range", `data-for` = id, `data-grows` = if (grows) "true",
               `aria-label` = paste(label, "slider"), min = min, max = max, step = step, value = value)
  )
}
