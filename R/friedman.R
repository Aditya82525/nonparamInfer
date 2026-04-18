#' Friedman Rank Sum Test
#'
#' @description Performs the Friedman test — a non-parametric equivalent of
#'   two-way ANOVA for repeated measures / blocked designs. It tests whether
#'   treatment effects differ across blocks (subjects), without assuming
#'   normality of the response variable.
#'
#' @param y  Either:
#'   \itemize{
#'     \item A numeric matrix where \strong{rows} represent blocks (e.g.
#'       subjects) and \strong{columns} represent treatments/conditions, or
#'     \item A numeric vector of observations when \code{groups} and
#'       \code{blocks} are supplied.
#'   }
#' @param groups  A vector giving the treatment/group label for each
#'   observation in \code{y} (used when \code{y} is a vector).
#' @param blocks  A vector giving the block label for each observation in
#'   \code{y} (used when \code{y} is a vector).
#'
#' @details
#' The Friedman statistic follows a chi-squared distribution with
#' \code{k - 1} degrees of freedom (\code{k} = number of treatments).
#'
#' @return A \code{nonparam_result} list containing:
#' \describe{
#'   \item{statistic}{The Friedman chi-squared statistic.}
#'   \item{p_value}{The asymptotic p-value.}
#'   \item{method}{Name of the test.}
#'   \item{df}{Degrees of freedom.}
#'   \item{data_name}{Description of the data.}
#' }
#'
#' @seealso \code{\link{kruskal_wallis}}, \code{\link[stats]{friedman.test}}
#' @export
#'
#' @examples
#' # Matrix interface (rows = subjects, columns = treatments)
#' pain_scores <- matrix(
#'   c(6, 5, 3,
#'     8, 7, 5,
#'     9, 8, 6,
#'     5, 4, 2,
#'     7, 6, 4),
#'   nrow = 5, byrow = TRUE,
#'   dimnames = list(
#'     paste0("Subject", 1:5),
#'     c("DrugA", "DrugB", "DrugC")
#'   )
#' )
#' friedman_test(pain_scores)
#'
#' # Long-format vector interface
#' y      <- c(6,5,3, 8,7,5, 9,8,6, 5,4,2, 7,6,4)
#' groups <- factor(rep(c("A","B","C"), times = 5))
#' blocks <- factor(rep(1:5, each = 3))
#' friedman_test(y, groups, blocks)
friedman_test <- function(y, groups = NULL, blocks = NULL) {
  if (is.matrix(y)) {
    if (!is.numeric(y))
      stop("`y` matrix must be numeric.", call. = FALSE)
    dname <- deparse(substitute(y))
    res   <- friedman.test(y)
  } else {
    if (!is.numeric(y))
      stop("`y` must be a numeric vector or matrix.", call. = FALSE)
    if (is.null(groups) || is.null(blocks))
      stop("Supply `groups` and `blocks` when `y` is a vector.", call. = FALSE)
    if (length(y) != length(groups) || length(y) != length(blocks))
      stop("`y`, `groups`, and `blocks` must all have the same length.",
           call. = FALSE)
    dname <- paste(deparse(substitute(y)), "| groups:", deparse(substitute(groups)))
    res   <- friedman.test(y, groups, blocks)
  }

  new_result(
    statistic = c(`Friedman chi-squared` = unname(res$statistic)),
    p_value   = res$p.value,
    method    = "Friedman Rank Sum Test",
    data_name = dname,
    extras    = list(df = unname(res$parameter))
  )
}
