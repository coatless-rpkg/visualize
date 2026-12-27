# Builds one entry of the table. `key` is the name R uses, as in dnorm() and
# pnorm(). The functions in `check`, `moments`, `support`, `symmetric` and
# `variable` receive the parameters in order. R's own functions are looked up
# when they are needed, so the installed package never holds a stale copy.
# `also` holds one more set of names for the parameters.
new_distribution <- function(key, type, name, varsymbols, defaults, check, moments, support,
                             symmetric = FALSE, variable = "X", also = NULL) {
  on_params <- function(f) {
    function(params, ...) if (is.function(f)) do.call(f, unname(as.list(params))) else f
  }
  checked <- function(params) {
    params <- unname(as.list(params))
    for (i in seq_along(params)) {
      need(is.numeric(params[[i]]) && length(params[[i]]) == 1 && is.finite(params[[i]]),
           sprintf("`%s` must be a single finite number.", names(defaults)[i]))
    }
    do.call(check, params)
    params
  }
  r_function <- function(prefix, x, params, ...) {
    f <- getExportedValue("stats", paste0(prefix, key))
    do.call(f, c(list(x), checked(params), list(...)))
  }
  # The arguments of dnorm() are x, mean, sd and log.
  in_r <- names(formals(getExportedValue("stats", paste0("d", key))))[seq_along(defaults) + 1]

  list(
    type = type,
    name = name,
    variable = on_params(variable),
    varsymbols = varsymbols,
    params = length(defaults),
    init = function(params, ...) {
      stats::setNames(do.call(moments, checked(params)), c("mean", "variance"))
    },
    density = function(x, params, ...) r_function("d", x, params, ...),
    probability = function(q, params, ...) r_function("p", q, params, ...),
    quantile = function(p, params, ...) r_function("q", p, params, ...),
    defaults = defaults,
    aliases = c(varsymbols, in_r, also),
    support = on_params(support),
    symmetric = on_params(symmetric)
  )
}

#' Visualize's Supported Distributions
#'
#' A list with one entry per supported distribution. Each entry holds the
#' functions and labels needed to draw that distribution.
#'
#' @format
#' Every entry is a list with these fields:
#' \describe{
#'   \item{`type`}{`"continuous"` or `"discrete"`.}
#'   \item{`name`}{Name used in the title, such as `"Poisson distribution"`.}
#'   \item{`variable`}{Letter for the random variable in the probability
#'     statement, or a function of `params` that returns one.}
#'   \item{`varsymbols`}{Symbols for the parameters, written the way
#'     [plotmath][grDevices::plotmath] expects them. `"mu"` is drawn as the
#'     Greek letter.}
#'   \item{`params`}{Number of parameters.}
#'   \item{`init(params, ...)`}{Returns the mean and the variance. `NaN` means
#'     undefined, `Inf` means infinite.}
#'   \item{`density(x, params, ...)`}{Density or probability mass at `x`.}
#'   \item{`probability(q, params, ...)`}{Probability of a value up to and
#'     including `q`. Accepts `lower.tail`.}
#'   \item{`quantile(p, params, ...)`}{Value with probability `p` below it.}
#' }
#' The entries that ship with the package also have:
#' \describe{
#'   \item{`defaults`}{Default parameters, named like the arguments of the
#'     matching function.}
#'   \item{`aliases`}{Other names for the parameters, in order: the symbols in
#'     the title, and the names that R's own functions use.}
#'   \item{`support(params)`}{Smallest and largest possible value.}
#'   \item{`symmetric(params)`}{Whether both sides mirror each other.}
#' }
#'
#' @section Supported distributions:
#' | Continuous | Name | Discrete | Name |
#' |:-----------|:-----|:---------|:-----|
#' | Beta | `beta` | Binomial | `binom` |
#' | Cauchy | `cauchy` | Geometric | `geom` |
#' | Chi-squared | `chisq` | Hypergeometric | `hyper` |
#' | Exponential | `exp` | Negative binomial | `nbinom` |
#' | F | `f` | Poisson | `pois` |
#' | Gamma | `gamma` | Wilcoxon rank sum | `wilcox` |
#' | Log-normal | `lnorm` | | |
#' | Logistic | `logis` | | |
#' | Normal | `norm` | | |
#' | Student's t | `t` | | |
#' | Uniform | `unif` | | |
#'
#' @name visualize.distributions
#' @author James Balamuta
#' @keywords internal
#' @seealso [visualize.it()]
#' @examples
#' # An entry for a distribution that visualize does not ship with.
#' weibull <- list(
#'   type = "continuous",
#'   name = "Weibull distribution",
#'   variable = "X",
#'   varsymbols = c("k", "lambda"),
#'   params = 2,
#'   init = function(params, ...) {
#'     k <- params[[1]]
#'     lambda <- params[[2]]
#'     c(lambda * gamma(1 + 1 / k), lambda^2 * (gamma(1 + 2 / k) - gamma(1 + 1 / k)^2))
#'   },
#'   density = function(x, params, ...) dweibull(x, params[[1]], params[[2]], ...),
#'   probability = function(q, params, ...) pweibull(q, params[[1]], params[[2]], ...),
#'   quantile = function(p, params, ...) qweibull(p, params[[1]], params[[2]], ...)
#' )
#' visualize.continuous(weibull, stat = 1, params = list(2, 1.5), section = "upper")
visualize.distributions <- list(

  # Continuous ----------------------------------------------------------------

  beta = new_distribution(
    "beta", "continuous", "Beta distribution",
    varsymbols = c("alpha", "beta"),
    defaults = list(alpha = 3, beta = 2),
    check = function(alpha, beta) {
      need_positive(alpha, "alpha")
      need_positive(beta, "beta")
    },
    moments = function(alpha, beta) {
      total <- alpha + beta
      c(alpha / total, alpha * beta / (total^2 * (total + 1)))
    },
    support = c(0, 1),
    symmetric = function(alpha, beta) alpha == beta
  ),

  cauchy = new_distribution(
    "cauchy", "continuous", "Cauchy distribution",
    varsymbols = c("location", "scale"),
    defaults = list(location = 2, scale = 1),
    check = function(location, scale) need_positive(scale, "scale"),
    moments = function(location, scale) c(NaN, NaN),
    support = c(-Inf, Inf),
    symmetric = TRUE
  ),

  chisq = new_distribution(
    "chisq", "continuous", "Chi-squared distribution",
    varsymbols = "df",
    defaults = list(df = 3),
    check = function(df) need_positive(df, "df"),
    moments = function(df) c(df, 2 * df),
    support = c(0, Inf),
    variable = "chi^2"
  ),

  exp = new_distribution(
    "exp", "continuous", "Exponential distribution",
    varsymbols = "theta",
    defaults = list(theta = 1),
    check = function(theta) need_positive(theta, "theta"),
    moments = function(theta) c(1 / theta, 1 / theta^2),
    support = c(0, Inf)
  ),

  f = new_distribution(
    "f", "continuous", "F distribution",
    varsymbols = c("df[1]", "df[2]"),
    defaults = list(df1 = 5, df2 = 4),
    check = function(df1, df2) {
      need_positive(df1, "df1")
      need_positive(df2, "df2")
    },
    moments = function(df1, df2) {
      if (df2 <= 2) return(c(Inf, NaN))
      mean <- df2 / (df2 - 2)
      if (df2 <= 4) return(c(mean, Inf))
      c(mean, 2 * df2^2 * (df1 + df2 - 2) / (df1 * (df2 - 2)^2 * (df2 - 4)))
    },
    support = c(0, Inf),
    variable = "F"
  ),

  gamma = new_distribution(
    "gamma", "continuous", "Gamma distribution",
    varsymbols = c("alpha", "theta"),
    defaults = list(alpha = 1, theta = 1),
    check = function(alpha, theta) {
      need_positive(alpha, "alpha")
      need_positive(theta, "theta")
    },
    moments = function(alpha, theta) c(alpha / theta, alpha / theta^2),
    support = c(0, Inf),
    also = c("alpha", "beta")
  ),

  lnorm = new_distribution(
    "lnorm", "continuous", "Log-normal distribution",
    varsymbols = c("mu[log]", "sigma[log]"),
    defaults = list(meanlog = 3, sdlog = 1),
    check = function(meanlog, sdlog) need_positive(sdlog, "sdlog"),
    moments = function(meanlog, sdlog) {
      c(exp(meanlog + sdlog^2 / 2), expm1(sdlog^2) * exp(2 * meanlog + sdlog^2))
    },
    support = c(0, Inf)
  ),

  logis = new_distribution(
    "logis", "continuous", "Logistic distribution",
    varsymbols = c("location", "scale"),
    defaults = list(location = 3, scale = 1),
    check = function(location, scale) need_positive(scale, "scale"),
    moments = function(location, scale) c(location, scale^2 * pi^2 / 3),
    support = c(-Inf, Inf),
    symmetric = TRUE
  ),

  norm = new_distribution(
    "norm", "continuous", "Normal distribution",
    varsymbols = c("mu", "sigma"),
    defaults = list(mu = 0, sd = 1),
    check = function(mu, sd) need_positive(sd, "sd"),
    moments = function(mu, sd) c(mu, sd^2),
    support = c(-Inf, Inf),
    symmetric = TRUE,
    variable = function(mu, sd) if (mu == 0 && sd == 1) "Z" else "X"
  ),

  t = new_distribution(
    "t", "continuous", "Student's t distribution",
    varsymbols = "df",
    defaults = list(df = 3),
    check = function(df) need_positive(df, "df"),
    moments = function(df) {
      if (df <= 1) return(c(NaN, NaN))
      c(0, if (df <= 2) Inf else df / (df - 2))
    },
    support = c(-Inf, Inf),
    symmetric = TRUE,
    variable = "T"
  ),

  unif = new_distribution(
    "unif", "continuous", "Uniform distribution",
    varsymbols = c("a", "b"),
    defaults = list(a = 0, b = 1),
    check = function(a, b) need(a < b, "`a` must be less than `b`."),
    moments = function(a, b) c((a + b) / 2, (b - a)^2 / 12),
    support = function(a, b) c(a, b),
    symmetric = TRUE
  ),

  # Discrete ------------------------------------------------------------------

  binom = new_distribution(
    "binom", "discrete", "Binomial distribution",
    varsymbols = c("n", "p"),
    defaults = list(size = 3, prob = .5),
    check = function(size, prob) {
      need_whole(size, "size", from = 1)
      need(prob >= 0 && prob <= 1, "`prob` must be between 0 and 1.")
    },
    moments = function(size, prob) c(size * prob, size * prob * (1 - prob)),
    support = function(size, prob) c(0, size),
    symmetric = function(size, prob) prob == 0.5
  ),

  geom = new_distribution(
    "geom", "discrete", "Geometric distribution",
    varsymbols = "p",
    defaults = list(prob = .3),
    check = function(prob) {
      need(prob > 0 && prob <= 1, "`prob` must be greater than 0 and at most 1.")
    },
    # R counts the failures before the first success, so the mean is one less
    # than the number of trials.
    moments = function(prob) c((1 - prob) / prob, (1 - prob) / prob^2),
    support = c(0, Inf)
  ),

  hyper = new_distribution(
    "hyper", "discrete", "Hypergeometric distribution",
    varsymbols = c("m", "n", "k"),
    defaults = list(m = 5, n = 4, k = 2),
    check = function(m, n, k) {
      need_whole(m, "m", from = 0)
      need_whole(n, "n", from = 0)
      need_whole(k, "k", from = 0)
      need(k <= m + n, "`k` must not be larger than `m + n`, the number of balls.")
    },
    moments = function(m, n, k) {
      total <- m + n
      p <- m / total
      c(k * p, if (total == 1) 0 else k * p * (1 - p) * (total - k) / (total - 1))
    },
    support = function(m, n, k) c(max(0, k - n), min(k, m)),
    symmetric = function(m, n, k) m == n || 2 * k == m + n
  ),

  nbinom = new_distribution(
    "nbinom", "discrete", "Negative binomial distribution",
    varsymbols = c("r", "p"),
    defaults = list(size = 6, prob = .5),
    check = function(size, prob) {
      need_positive(size, "size")
      need(prob > 0 && prob <= 1, "`prob` must be greater than 0 and at most 1.")
    },
    # As with the geometric distribution, R counts failures and not trials.
    moments = function(size, prob) c(size * (1 - prob) / prob, size * (1 - prob) / prob^2),
    support = c(0, Inf)
  ),

  pois = new_distribution(
    "pois", "discrete", "Poisson distribution",
    varsymbols = "lambda",
    defaults = list(lambda = 3.5),
    check = function(lambda) need_positive(lambda, "lambda"),
    moments = function(lambda) c(lambda, lambda),
    support = c(0, Inf)
  ),

  wilcox = new_distribution(
    "wilcox", "discrete", "Wilcoxon rank sum distribution",
    varsymbols = c("m", "n"),
    defaults = list(m = 7, n = 3),
    check = function(m, n) {
      need_whole(m, "m", from = 1)
      need_whole(n, "n", from = 1)
    },
    moments = function(m, n) c(m * n / 2, m * n * (m + n + 1) / 12),
    support = function(m, n) c(0, m * n),
    symmetric = TRUE,
    variable = "W"
  )
)
