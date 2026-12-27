

<!-- README.md is generated from README.qmd. Please edit that file -->

# visualize <a href="https://r-pkg.thecoatlessprofessor.com/visualize/"><picture><source media="(prefers-color-scheme: dark)" srcset="man/figures/logo-visualize-dark-animated.svg"><img src="man/figures/logo-visualize-light-animated.svg" width="170" align="right" alt="The logo of visualize: a bell curve above the word visualize. The dots of its two i's mark where the filled area begins and ends."></picture></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/coatless-rpkg/visualize/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/coatless-rpkg/visualize/actions/workflows/R-CMD-check.yaml)
[![CRAN RStudio mirror downloads](https://cranlogs.r-pkg.org/badges/visualize)](https://www.r-pkg.org/pkg/visualize)
[![CRAN status](https://www.r-pkg.org/badges/version/visualize)](https://CRAN.R-project.org/package=visualize)
<!-- badges: end -->

The goal of visualize is to graph a probability distribution and to highlight the
region you ask about: a lower tail, an upper tail, both tails, or everything between
two values. The graph shows the probability of that region, and the mean and variance
of the distribution.

<picture><source media="(prefers-color-scheme: dark)" srcset="man/figures/anatomy-dark.svg"><img src="man/figures/anatomy.svg" alt="An annotated graph of a binomial distribution with 12 trials and a success probability of 0.5. The title names the distribution and its parameters. Below it stands the question and its answer: the probability of more than 4 and at most 8 is 0.733. The bars from 5 to 8 are filled, and their heights add up to 0.733. The other bars are gray. On the number line below the axis, an open dot at 4 means that 4 is left out, and a solid dot at 8 means that 8 counts. The last line gives the mean, 6, and the variance, 3." width="100%"></picture>

[Try it in your web browser](https://r-pkg.thecoatlessprofessor.com/visualize/demo/),
without R.

## Installation

You can install the released version of visualize from
[CRAN](https://CRAN.R-project.org) with:

``` r
install.packages("visualize")
```

And the development version from [GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("coatless-rpkg/visualize")
```

## Examples

Every distribution has its own function, such as `visualize.norm()` for the normal
distribution. `stat` says where the region ends, and `section` which part you want:
`"lower"`, `"upper"`, `"bounded"` or `"tails"`.

``` r
library(visualize)
visualize.norm(stat = c(-1.96, 1.96), section = "tails")
```

<img src="man/figures/README-normal-1.png" alt="The standard normal distribution. The areas up to minus 1.96 and from 1.96 on are filled, and their probability is 0.05." width="75%" />

The other arguments are the parameters of the distribution. For counts, `strict`
decides whether a statistic is left out (`<`) or included (`<=`):

``` r
visualize.pois(stat = c(4, 6), lambda = 3.5, section = "bounded", strict = c(TRUE, FALSE))
```

<img src="man/figures/README-poisson-1.png" alt="The Poisson distribution with a mean of 3.5. The bars at 5 and 6 are filled, with an open dot at 4 and a solid dot at 6 on the number line. The probability is 0.209." width="75%" />

`visualize.compare()` puts several distributions on one graph:

``` r
visualize.compare(
  distribution("t", df = 2),
  distribution("t", df = 10),
  distribution("norm"),
  stat = 2, section = "upper"
)
```

<img src="man/figures/README-compare-1.png" alt="Student's t distribution with 2 and with 10 degrees of freedom, and the standard normal distribution. The areas from 2 on are filled. Their probabilities are 0.0918, 0.0367 and 0.0228." width="75%" />

`visualize.app()` opens an app in which you can change everything with sliders. It
needs the packages shiny and bslib.

## Learn more

- [Reading a graph](https://r-pkg.thecoatlessprofessor.com/visualize/articles/visualize.html)
  explains the marks, the regions, and how to change the colors or use ggplot2.
- [Less than or at most?](https://r-pkg.thecoatlessprofessor.com/visualize/articles/strict-bounds.html)
  shows when it matters whether the statistic itself counts.
- [Choosing a distribution](https://r-pkg.thecoatlessprofessor.com/visualize/articles/choosing-a-distribution.html)
  helps to find the right one of the 17 distributions.
- [Comparing distributions](https://r-pkg.thecoatlessprofessor.com/visualize/articles/comparing-distributions.html)
  shows how they lead to each other.

## Author

James Joseph Balamuta

## Citing the `visualize` package

To ensure future development of the package, please cite `visualize`
package if used during an analysis or simulation study. Citation information
for the package may be acquired by using in *R*:

``` r
citation("visualize")
```

## License

MIT License
