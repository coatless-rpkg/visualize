# Every supported distribution with parameters that sit away from the defaults,
# so a swapped or dropped parameter shows up. `stat` holds two values that are
# reasonable for the distribution, `args` the matching arguments in `stats`.
cases <- list(
  beta   = list(params = list(alpha = 4, beta = 3),            args = list(shape1 = 4, shape2 = 3),        stat = c(0.4, 0.7)),
  binom  = list(params = list(size = 12, prob = 0.35),         args = list(size = 12, prob = 0.35),        stat = c(3, 6)),
  cauchy = list(params = list(location = 5, scale = 3),        args = list(location = 5, scale = 3),       stat = c(3, 8)),
  chisq  = list(params = list(df = 6),                         args = list(df = 6),                        stat = c(4, 9)),
  exp    = list(params = list(theta = 2),                      args = list(rate = 2),                      stat = c(0.3, 1)),
  f      = list(params = list(df1 = 6, df2 = 11),              args = list(df1 = 6, df2 = 11),             stat = c(0.6, 2)),
  gamma  = list(params = list(alpha = 3, theta = 2),           args = list(shape = 3, rate = 2),           stat = c(1, 2.5)),
  geom   = list(params = list(prob = 0.35),                    args = list(prob = 0.35),                   stat = c(1, 3)),
  hyper  = list(params = list(m = 14, n = 5, k = 4),           args = list(m = 14, n = 5, k = 4),          stat = c(2, 3)),
  lnorm  = list(params = list(meanlog = 1, sdlog = 0.5),       args = list(meanlog = 1, sdlog = 0.5),      stat = c(2, 5)),
  logis  = list(params = list(location = 4, scale = 2),        args = list(location = 4, scale = 2),       stat = c(1, 6)),
  nbinom = list(params = list(size = 10, prob = 0.35),         args = list(size = 10, prob = 0.35),        stat = c(12, 20)),
  norm   = list(params = list(mu = 5, sd = 3),                 args = list(mean = 5, sd = 3),              stat = c(3, 6)),
  pois   = list(params = list(lambda = 3.5),                   args = list(lambda = 3.5),                  stat = c(4, 6)),
  t      = list(params = list(df = 4),                         args = list(df = 4),                        stat = c(-1, 2)),
  unif   = list(params = list(a = 1, b = 7),                   args = list(min = 1, max = 7),              stat = c(3, 6)),
  wilcox = list(params = list(m = 5, n = 4),                   args = list(m = 5, n = 4),                  stat = c(6, 12))
)

discrete <- c("binom", "geom", "hyper", "nbinom", "pois", "wilcox")
sections <- c("lower", "bounded", "upper", "tails")

# Calls R's own function, such as pnorm(), for a case.
r_fun <- function(prefix, name, x, ...) {
  do.call(getExportedValue("stats", paste0(prefix, name)), c(list(x), cases[[name]]$args, list(...)))
}
