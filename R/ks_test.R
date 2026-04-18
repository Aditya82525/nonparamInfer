#' Kolmogorov-Smirnov Test
#'
#' @description Performs the one-sample or two-sample Kolmogorov-Smirnov (KS)
#'   test. The KS test is distribution-free and compares the empirical
#'   cumulative distribution function (ECDF) of a sample to a reference
#'   distribution (one-sample), or two ECDFs against each other (two-sample).
#'
#' @param x          Numeric vector. The sample to test.
#' @param y          Either a numeric vector (two-sample KS) or a character
#'   string naming a continuous distribution function whose CDF is available
#'   as \code{p<y>} (e.g. \code{"norm"}, \code{"exp"}, \code{"unif"}).
#'   Defaults to \code{"norm"} for a one-sample test against the standard
#'   normal distribution.
#' @param alternative Character string: \code{"two.sided"} (default),
#'   \code{"greater"}, or \code{"less"}.
#' @param exact       Logical or \code{NULL} (default). Whether to compute an
#'   exact p-value.
#' @param ...         Additional parameters for the reference distribution CDF
#'   (e.g. \code{mean = 5, sd = 2} for \code{y = "norm"}).
#'
#' @details
#' For the two-sample case, the KS statistic D is the supremum of the
#' absolute differences between the two ECDFs. For the one-sample case, it
#' compares the ECDF of \code{x} to a theoretical CDF.
#'
#' @return A \code{nonparam_result} list containing:
#' \describe{
#'   \item{statistic}{The D test statistic.}
#'   \item{p_value}{The p-value.}
#'   \item{method}{Name of the test.}
#'   \item{alternative}{The alternative hypothesis.}
#'   \item{data_name}{Description of the data.}
#' }
#'
#' @seealso \code{\link[stats]{ks.test}}
#' @export
#'
#' @examples
#' # One-sample: test normality
#' set.seed(1)
#' x <- rnorm(100, mean = 2, sd = 1)
#' ks_test(x, "norm", mean = 2, sd = 1)
#'
#' # Two-sample: compare two distributions
#' set.seed(2)
#' a <- rnorm(80)
#' b <- rnorm(80, mean = 0.5)
#' ks_test(a, b)
#'
#' # One-sample: test against uniform
#' u <- runif(50)
#' ks_test(u, "unif")
ks_test <- function(x, y = "norm", alternative = "two.sided",
                    exact = NULL, ...) {
  if (!is.numeric(x))
    stop("`x` must be a numeric vector.", call. = FALSE)
  alternative <- match.arg(alternative, c("two.sided", "less", "greater"))

  is_two_sample <- is.numeric(y)
  dname <- if (is_two_sample)
    paste(deparse(substitute(x)), "and", deparse(substitute(y)))
  else
    paste(deparse(substitute(x)), "against", y, "distribution")

  res <- ks.test(x, y, ..., alternative = alternative, exact = exact)

  new_result(
    statistic   = c(D = unname(res$statistic)),
    p_value     = res$p.value,
    method      = if (is_two_sample) "Two-Sample Kolmogorov-Smirnov Test"
                  else "One-Sample Kolmogorov-Smirnov Test",
    alternative = res$alternative,
    data_name   = dname
  )
}
