#' Wilcoxon Rank-Sum Test (Mann-Whitney U Test)
#'
#' @description Performs the Wilcoxon rank-sum test (also known as the
#'   Mann-Whitney U test) to compare two independent samples. This is a
#'   non-parametric alternative to the two-sample t-test and does **not**
#'   assume normality.
#'
#' @param x          Numeric vector. First independent sample.
#' @param y          Numeric vector. Second independent sample.
#' @param alternative Character string specifying the alternative hypothesis:
#'   \code{"two.sided"} (default), \code{"greater"}, or \code{"less"}.
#' @param exact       Logical or \code{NULL} (default). Whether to compute an
#'   exact p-value. Passed directly to \code{\link[stats]{wilcox.test}}.
#' @param correct     Logical. Apply continuity correction (default \code{TRUE}).
#' @param conf.int    Logical. Compute a confidence interval for the location
#'   shift (default \code{FALSE}).
#' @param conf.level  Numeric in (0,1). Confidence level (default \code{0.95}).
#'
#' @return A \code{nonparam_result} list containing:
#' \describe{
#'   \item{statistic}{The W test statistic.}
#'   \item{p_value}{The p-value.}
#'   \item{method}{Name of the test.}
#'   \item{alternative}{The alternative hypothesis string.}
#'   \item{data_name}{Names of the input vectors.}
#' }
#'
#' @seealso \code{\link{wilcoxon_signed_rank}}, \code{\link[stats]{wilcox.test}}
#' @export
#'
#' @examples
#' set.seed(42)
#' group_a <- c(12, 15, 14, 10, 13, 17)
#' group_b <- c(20, 22, 18, 25, 19, 23)
#' result <- wilcoxon_rank_sum(group_a, group_b)
#' print(result)
#'
#' # One-sided test
#' wilcoxon_rank_sum(group_a, group_b, alternative = "less")
wilcoxon_rank_sum <- function(x, y,
                               alternative = "two.sided",
                               exact       = NULL,
                               correct     = TRUE,
                               conf.int    = FALSE,
                               conf.level  = 0.95) {
  # Input validation
  if (!is.numeric(x) || !is.numeric(y))
    stop("`x` and `y` must be numeric vectors.", call. = FALSE)
  if (length(x) < 1L || length(y) < 1L)
    stop("`x` and `y` must each have at least one observation.", call. = FALSE)
  alternative <- match.arg(alternative, c("two.sided", "less", "greater"))

  dname <- paste(deparse(substitute(x)), "and", deparse(substitute(y)))

  res <- wilcox.test(x, y,
                     alternative = alternative,
                     exact       = exact,
                     correct     = correct,
                     conf.int    = conf.int,
                     conf.level  = conf.level)

  extras <- list()
  if (conf.int && !is.null(res$conf.int)) {
    extras$conf.int   <- res$conf.int
    extras$conf.level <- attr(res$conf.int, "conf.level")
  }
  if (!is.null(res$estimate)) {
    extras$estimate <- res$estimate
  }

  new_result(
    statistic   = c(W = unname(res$statistic)),
    p_value     = res$p.value,
    method      = "Wilcoxon Rank-Sum Test (Mann-Whitney U)",
    alternative = res$alternative,
    data_name   = dname,
    extras      = extras
  )
}


#' Wilcoxon Signed-Rank Test
#'
#' @description Performs the Wilcoxon signed-rank test for a single sample
#'   against a hypothesised median, or for paired samples. This is a
#'   non-parametric alternative to the one-sample or paired t-test.
#'
#' @param x          Numeric vector. If \code{y} is \code{NULL} (default),
#'   a one-sample test is performed against \code{mu}. If \code{y} is
#'   supplied, a paired test on the differences \code{x - y} is performed.
#' @param y          Numeric vector of paired observations (optional).
#' @param mu         Numeric. Hypothesised median under H0 (default \code{0}).
#' @param alternative Character string: \code{"two.sided"} (default),
#'   \code{"greater"}, or \code{"less"}.
#' @param exact       Logical or \code{NULL} (default).
#' @param correct     Logical. Apply continuity correction (default \code{TRUE}).
#' @param conf.int    Logical. Compute confidence interval (default \code{FALSE}).
#' @param conf.level  Numeric in (0,1). Confidence level (default \code{0.95}).
#'
#' @return A \code{nonparam_result} list containing:
#' \describe{
#'   \item{statistic}{The V test statistic.}
#'   \item{p_value}{The p-value.}
#'   \item{method}{Name of the test.}
#'   \item{alternative}{The alternative hypothesis.}
#'   \item{data_name}{Name(s) of the input vector(s).}
#' }
#'
#' @seealso \code{\link{wilcoxon_rank_sum}}, \code{\link[stats]{wilcox.test}}
#' @export
#'
#' @examples
#' # One-sample: is the median equal to 50?
#' scores <- c(48, 55, 52, 47, 61, 43, 58, 50, 49, 53)
#' wilcoxon_signed_rank(scores, mu = 50)
#'
#' # Paired: before vs after treatment
#' before <- c(200, 220, 215, 198, 230)
#' after  <- c(185, 200, 210, 190, 215)
#' wilcoxon_signed_rank(before, after)
wilcoxon_signed_rank <- function(x, y         = NULL,
                                  mu          = 0,
                                  alternative = "two.sided",
                                  exact       = NULL,
                                  correct     = TRUE,
                                  conf.int    = FALSE,
                                  conf.level  = 0.95) {
  if (!is.numeric(x))
    stop("`x` must be a numeric vector.", call. = FALSE)
  if (!is.null(y) && !is.numeric(y))
    stop("`y` must be a numeric vector.", call. = FALSE)
  alternative <- match.arg(alternative, c("two.sided", "less", "greater"))

  dname <- if (is.null(y)) deparse(substitute(x)) else
    paste(deparse(substitute(x)), "and", deparse(substitute(y)))

  res <- wilcox.test(x, y,
                     mu          = mu,
                     paired      = !is.null(y),
                     alternative = alternative,
                     exact       = exact,
                     correct     = correct,
                     conf.int    = conf.int,
                     conf.level  = conf.level)

  extras <- list()
  if (conf.int && !is.null(res$conf.int)) {
    extras$conf.int   <- res$conf.int
    extras$conf.level <- attr(res$conf.int, "conf.level")
  }
  if (!is.null(res$estimate)) {
    extras$estimate <- res$estimate
  }

  new_result(
    statistic   = c(V = unname(res$statistic)),
    p_value     = res$p.value,
    method      = if (is.null(y)) "Wilcoxon Signed-Rank Test (one-sample)"
                  else "Wilcoxon Signed-Rank Test (paired)",
    alternative = res$alternative,
    data_name   = dname,
    extras      = extras
  )
}
