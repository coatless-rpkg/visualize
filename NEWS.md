# visualize 5.0.0 - Live Update - "Seeing is Comparing"

Calls written for 4.5.0 keep working. Some of them now report different
numbers, because those numbers were wrong before. See the bug fixes below.

## NEW

- `visualize.compare()` draws up to six distributions on one graph, continuous
  and discrete ones together, and compares their probabilities (#6). Name them
  with `distribution()`, as in `distribution("norm", mu = 100, sd = 15)`.
- Every function has the arguments `fill` and `outline` to change the colors of
  the highlighted region. Set `options(visualize.fill = , visualize.outline = )`
  to change them for a whole document (#11).
- Graphs can be drawn with ggplot2. Use `engine = "ggplot2"` to get a ggplot
  that you can add to, or `options(visualize.engine = "ggplot2")` to switch a
  whole document. ggplot2 is optional, and base graphics remain the default.
- `visualize.app()` opens an app to explore and compare distributions. It needs
  the suggested packages shiny and bslib. The same app runs in a web browser
  without R at <https://r-pkg.thecoatlessprofessor.com/visualize/demo/>.
- Functions return the probability, mean, variance and plotted data. Use
  `engine = "none"` to compute them without drawing.
- `visualize.wilcox()` supports `strict`.
- Four articles with annotated figures explain how to read a graph, when `<` and
  `<=` differ, which distribution to choose, and how distributions relate. Start
  with `vignette("visualize")`.
- The package has a logo, in a light and a dark version. The dots of its two i's
  are the marks of a region: the open one leaves its value out, the solid one
  includes it.

## CHANGES

- The probability marks are back. A number line below the axis shows the region:
  an open dot leaves its value out (<), a solid dot includes it, and an arrow
  means that the distribution goes on past the edge of the graph. The marks line
  up with the axis and with the bars.
- Graphs show the whole distribution, and stretch to a statistic that lies
  outside of it. The values on the axis are the values of the distribution, so
  functions such as `abline()` line up with bars, too.
- The statistic is printed in bold on the axis, and labels no longer overlap.
  Text sizes and marks adapt when a plot window is resized.
- Numbers that you type appear the way you typed them. Computed ones, such as the
  variance, have four digits instead of three.
- Text takes the foreground color, so `par(bg = "black", fg = "white")` is all
  it takes to draw on a dark background.
- Statistics can be given in any order. So can the parameters of
  `visualize.it()`, as long as they have names. It understands those of the
  matching function and those that R uses, such as `mean` for `mu`, and warns
  about any other name.
- A region from 3 to 3 is labeled as what it is, `P(X = 3)`.
- Statistics that are not whole numbers are no longer rounded for discrete
  distributions, so `visualize.pois(2.7)` shows the probability of at most 2.7.
- Functions stop with a message that names the problem when a parameter is not
  allowed.
- `visualize.distributions` is now plain code. Its entries gained `defaults`,
  `support` and `symmetric`, and its help page explains how to write your own.
- The website has a light and a dark theme and groups the functions by what you
  look at: counts, measurements and test statistics.
- Switched `README` to use `README.qmd`.

## BUG FIXES

- Corrected the mean and variance of the exponential and the gamma
  distribution (#15).
- Corrected the mean of the geometric and the negative binomial distribution. R
  counts the failures before a success, and not the trials.
- `visualize.logis()` used the location as the scale, so its graph, probability
  and variance were wrong whenever the two differed.
- The title of the hypergeometric distribution showed `m` and `n` the wrong way
  round.
- The Wilcoxon rank sum distribution is discrete and is drawn with bars. Its
  bounded, upper and two-tailed probabilities missed the statistic itself.
- `visualize.t()` works with one or two degrees of freedom.
- Reports an infinite mean or variance of the F and the t distribution as
  infinite, and an undefined one as undefined.
- Small upper tails are no longer shown as 0.
- `visualize.it()` works with its own default arguments.

# visualize 4.5.0 - Hotfix - "Seeing is Greek"

## CHANGES

- Removed unicode to display variables and inequalities per CRAN request.
- Increased the required R version to v4.0.0.
- Switched deployment from Travis to GitHub Actions
- Added a pkgdown website.

# visualize 4.4.0 - Hotfix - "Seeing is Refreshing"

## CHANGES

- Updated package structure to reflect modern practices (#9)
- Switched documentation to use `markdown` (#9). 
- Improved the `README.Rmd` file with new examples (#10).

# visualize 4.3.0 - Hotfix - "Seeing is Modern"

## CHANGES

- Switched `visualize.distribution` from being made on library load to
  being an internal data set stored in `sysdata.rda` with build files
  stored in `data-raw` (#1)
- Switched documentation from Rd over to
  [`roxygen2`](https://cran.r-project.org/package=roxygen2) using
  [`Rd2roxygen`](https://cran.r-project.org/package=Rd2roxygen) (#2)
  
## MINOR CHANGES

- Switched `NEWS` to `NEWS.md` to take advantage of Markdown formatting. (#5)
- Switched `README` to use `README.Rmd`, which generates `README.md`. (#4)
- Added links to GitHub repository in `DESCRIPTION` file

## BUG FIX

- Corrected outstanding CRAN checks related to malformed `DESCRIPTION` file
  and need to import functions (#3)

# visualize 4.2.0 - Hotfix - "Seeing is Educational"

- A big thanks to Psychology Drs. Sharon Klinkenberg of the
  University of Amsterdam, who reported many of the bugs that were
  addressed in this release!

## MINOR CHANGES

- Error handling has been modified such that when improper parameters are
  supplied in the following scenarios the program will not render a graph and
  provide log out as to why the graph did not render:
    - Supply 1 statistic for a bounded or tails condition now stops the program
      from generating a graph. In the console, the user will receive: 
    
    > "Supplied stat length < 2 and section="<bounded,tails>" requires two statistics.
    >  Please resubmit with parameter stat=c(lower,upper)."
    
    - Supply 2 statistics but do not request a bounded or tails condition now
      stops the program from generating a graph. In the console, users will
      receive:
    
    >  "Supplied stat length > 1 and section="<lower,upper>" requires one
      statistic. Please resubmit with stat=your_test_statistic." 
    
    - Supply only 1 strict value for discrete distributions and request bounded
      or tails, then the strict value will apply to both ends. In the console,
      users will receive:
    
    >  "Supplied strict length < 2, setting inequalities to "<strict, equal to>"
      inequality."
      
- A warning is now issued when requesting tails option for a nonsymmetric
  distribution.

## BUG FIXES

- Area for the F distribution should now render more reliably underneath the
  probability density function plot.
- F Distribution correctly renders F-Statistic instead of T-Statistic.
- F Distribution's parameters (df1,df2) are now correctly rendered.
- If a test statistic for a continuous distribution begins above or below the
  graph's bounds, then the graph will render without a highlighted area.
- All graphs involving nonsymmertric distributions now begin on the x-axis at 0.


# visualize 4.1.0 - Hotfix - "Seeing is Windowed"

## BUG FIX

- Documentation should no longer disappear off screen.

# visualize 4.0.0 - Live Update - "Seeing is Split"

## NEW

- Two tail evaluations for both continuous and discrete distributions!
- Highlighted shading in continuous distributions!
- Start and End markers for test statistic(s) on x-axis!

## DOCUMENTATION

- Updated visualize.<dist> functions to account for new section request.

# visualize 3.0.0 - Live Update - "Seeing is Strict"

## NEW

- Evaluate probabilities with strict inequalities!

## MINOR CHANGES

- Rewrote sections to increase efficiency and reliability.

# visualize 2.2.0 - Hotfix - "Seeing is Correct"

## BUG FIX

- Corrects rendering issue with supplied stat not meeting certain criteria.

# visualize 2.1.0 - Hotfix - "Seeing is Off"

## BUG FIXES

- Corrects minor graphing labels.
- Revised error handling.

# visualize 2.0.0 - Live Update - "Seeing is Believing"

## NEW

- Support for the following Continuous Distributions:
  Cauchy, F, Log Normal, Logistic, T, and Wilcox.
- Bar graph rendering for discrete probability distributions.

## MINOR CHANGES

- Rewritten Distribution Wrapper

# visualize 1.0.0 - Live Update - "Seeing is Magic"

## NEW

- Graph the PDF or PMF of a probability function and determine the probability
  enclosed.
- See characteristics of the distribution requested
  (Parameters, Mean, and Variance).
- Supported Continuous Distributions: 
  Chi-squared, beta, gamma, exponential, uniform, and normal.
- Supported Discrete Distributions: 
  Geometric, binomial, poisson, hypergeometric, and negative binomial.

## THANKS

- Visualize was made as an independent study project to learn about creating
  r-packages and explore probability distributions that was approved and 
  mentored by Statistics Professor Jeffrey A Douglas at the
  University of Illinois at Urbana-Champaign (UIUC).
