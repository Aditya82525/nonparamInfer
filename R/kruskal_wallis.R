#' Kruskal-Wallis Rank Sum Test
#'
#' @description Performs the Kruskal-Wallis one-way analysis of variance by
#'   ranks — a non-parametric equivalent of one-way ANOVA that tests whether
#'   samples originate from the same distribution. It requires **independent**
#'   samples and **does not** assume normality.
#'
#' @param x  Either a numeric vector of observations \strong{or} a list of
#'   numeric vectors (one per group). If a numeric vector, \code{g} must be
#'   provided.
#' @param g  A vector or factor giving the group label for each element of
#'   \code{x}. Ignored when \code{x} is a list.
#' @param ...  Additional arguments passed to \code{\link[stats]{kruskal.test}}.
#'
#' @details
#' When \code{x} is a list, it is passed directly to \code{kruskal.test}.
#' When \code{x} is a vector, \code{g} is coerced to a factor and the pair
#' is passed as a formula internally.
#'
#' The Kruskal-Wallis statistic (chi-squared approximation) has
#' \code{k - 1} degrees of freedom, where \code{k} is the number of groups.
#'
#' @return A \code{nonparam_result} list containing:
#' \describe{
#'   \item{statistic}{The chi-squared test statistic (H).}
#'   \item{p_value}{The asymptotic p-value.}
#'   \item{method}{Name of the test.}
#'   \item{df}{Degrees of freedom.}
#'   \item{data_name}{Description of the input data.}
#' }
#'
#' @seealso \code{\link{friedman_test}}, \code{\link[stats]{kruskal.test}}
#' @export
#'
#' @examples
#' # Using a numeric vector + grouping factor
#' scores <- c(23, 25, 20, 30, 28, 35, 40, 38, 42, 15, 18, 22)
#' groups <- factor(rep(c("A", "B", "C"), each = 4))
#' kruskal_wallis(scores, groups)
#'
#' # Using a list of group vectors
#' group_list <- list(
#'   control   = c(2.1, 2.5, 1.8, 2.3),
#'   treatment = c(3.1, 3.5, 2.9, 3.3),
#'   placebo   = c(2.2, 2.0, 2.4, 2.1)
#' )
#' kruskal_wallis(group_list)
kruskal_wallis <- function(x, g = NULL, ...) {
  if (is.list(x)) {
    # Validate each element
    if (!all(vapply(x, is.numeric, logical(1L))))
      stop("All elements of `x` (list) must be numeric vectors.", call. = FALSE)
    dname <- deparse(substitute(x))
    res   <- kruskal.test(x, ...)
  } else {
    if (!is.numeric(x))
      stop("`x` must be a numeric vector or a list of numeric vectors.",
           call. = FALSE)
    if (is.null(g))
      stop("`g` must be supplied when `x` is a numeric vector.", call. = FALSE)
    if (length(x) != length(g))
      stop("`x` and `g` must have the same length.", call. = FALSE)
    g     <- as.factor(g)
    dname <- paste(deparse(substitute(x)), "by", deparse(substitute(g)))
    res   <- kruskal.test(x, g, ...)
  }

  new_result(
    statistic = c(`Kruskal-Wallis chi-squared` = unname(res$statistic)),
    p_value   = res$p.value,
    method    = "Kruskal-Wallis Rank Sum Test",
    data_name = dname,
    extras    = list(df = unname(res$parameter))
  )
}
