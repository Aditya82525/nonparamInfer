#' Spearman Rank Correlation Test
#'
#' @description Computes Spearman's rank correlation coefficient (\eqn{\rho})
#'   between two numeric variables and tests the null hypothesis of no
#'   monotonic association. Unlike Pearson's r, Spearman's rho is robust to
#'   outliers and does not assume bivariate normality.
#'
#' @param x          Numeric vector. First variable.
#' @param y          Numeric vector. Second variable (same length as \code{x}).
#' @param alternative Character string: \code{"two.sided"} (default),
#'   \code{"greater"}, or \code{"less"}.
#' @param exact       Logical or \code{NULL} (default). Whether to compute an
#'   exact p-value (feasible only for small samples without ties).
#' @param continuity  Logical. Apply a continuity correction in the normal
#'   approximation (default \code{FALSE}).
#'
#' @return A \code{nonparam_result} list containing:
#' \describe{
#'   \item{statistic}{The test statistic (S).}
#'   \item{p_value}{The p-value.}
#'   \item{method}{Name of the test.}
#'   \item{alternative}{The alternative hypothesis.}
#'   \item{estimate}{Spearman's rho (\eqn{\rho}).}
#'   \item{data_name}{Description of the data.}
#' }
#'
#' @seealso \code{\link{kendall_cor}}, \code{\link[stats]{cor.test}}
#' @export
#'
#' @examples
#' # Positive monotonic relationship
#' study_hours <- c(1, 2, 3, 4, 5, 6, 7, 8)
#' exam_scores <- c(45, 55, 60, 65, 72, 78, 85, 90)
#' spearman_cor(study_hours, exam_scores)
#'
#' # Data with outliers (where Spearman outperforms Pearson)
#' x <- c(1:9, 100)
#' y <- c(2, 4, 3, 6, 5, 8, 7, 9, 10, 11)
#' spearman_cor(x, y)
spearman_cor <- function(x, y,
                          alternative = "two.sided",
                          exact       = NULL,
                          continuity  = FALSE) {
  if (!is.numeric(x) || !is.numeric(y))
    stop("`x` and `y` must be numeric vectors.", call. = FALSE)
  if (length(x) != length(y))
    stop("`x` and `y` must have the same length.", call. = FALSE)
  if (length(x) < 3L)
    stop("At least 3 observations are required.", call. = FALSE)
  alternative <- match.arg(alternative, c("two.sided", "less", "greater"))

  dname <- paste(deparse(substitute(x)), "and", deparse(substitute(y)))

  res <- cor.test(x, y,
                  method      = "spearman",
                  alternative = alternative,
                  exact       = exact,
                  continuity  = continuity)

  new_result(
    statistic   = c(S = unname(res$statistic)),
    p_value     = res$p.value,
    method      = "Spearman's Rank Correlation Test",
    alternative = res$alternative,
    data_name   = dname,
    extras      = list(estimate = c(`rho` = unname(res$estimate)))
  )
}


#' Kendall's Tau Correlation Test
#'
#' @description Computes Kendall's rank correlation coefficient (\eqn{\tau})
#'   between two numeric variables and tests the null hypothesis of no
#'   monotonic association. Kendall's \eqn{\tau} is based on concordant and
#'   discordant pairs and is particularly useful for small samples or data with
#'   many ties.
#'
#' @param x          Numeric vector. First variable.
#' @param y          Numeric vector. Second variable (same length as \code{x}).
#' @param alternative Character string: \code{"two.sided"} (default),
#'   \code{"greater"}, or \code{"less"}.
#' @param exact       Logical or \code{NULL} (default). Whether to compute an
#'   exact p-value.
#' @param continuity  Logical. Apply a continuity correction (default
#'   \code{FALSE}).
#'
#' @details
#' This function uses \code{method = "kendall"} inside \code{cor.test}.
#' Both \eqn{\tau_a} and \eqn{\tau_b} are available; \code{cor.test} returns
#' \eqn{\tau_b} when ties are present.
#'
#' @return A \code{nonparam_result} list containing:
#' \describe{
#'   \item{statistic}{The test statistic (T).}
#'   \item{p_value}{The p-value.}
#'   \item{method}{Name of the test.}
#'   \item{alternative}{The alternative hypothesis.}
#'   \item{estimate}{Kendall's tau (\eqn{\tau}).}
#'   \item{data_name}{Description of the data.}
#' }
#'
#' @seealso \code{\link{spearman_cor}}, \code{\link[stats]{cor.test}}
#' @export
#'
#' @examples
#' # Concordant pairs
#' x <- c(1, 2, 3, 4, 5)
#' y <- c(5, 6, 7, 8, 9)
#' kendall_cor(x, y)
#'
#' # Discordant pairs
#' x2 <- c(1, 2, 3, 4, 5)
#' y2 <- c(9, 7, 5, 3, 1)
#' kendall_cor(x2, y2)
kendall_cor <- function(x, y,
                         alternative = "two.sided",
                         exact       = NULL,
                         continuity  = FALSE) {
  if (!is.numeric(x) || !is.numeric(y))
    stop("`x` and `y` must be numeric vectors.", call. = FALSE)
  if (length(x) != length(y))
    stop("`x` and `y` must have the same length.", call. = FALSE)
  if (length(x) < 3L)
    stop("At least 3 observations are required.", call. = FALSE)
  alternative <- match.arg(alternative, c("two.sided", "less", "greater"))

  dname <- paste(deparse(substitute(x)), "and", deparse(substitute(y)))

  res <- cor.test(x, y,
                  method      = "kendall",
                  alternative = alternative,
                  exact       = exact,
                  continuity  = continuity)

  new_result(
    statistic   = c(T = unname(res$statistic)),
    p_value     = res$p.value,
    method      = "Kendall's Tau Correlation Test",
    alternative = res$alternative,
    data_name   = dname,
    extras      = list(estimate = c(`tau` = unname(res$estimate)))
  )
}
