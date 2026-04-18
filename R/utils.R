#' Create a nonparam_result object
#'
#' @description Internal constructor used by all test functions to return a
#'   consistent, tidy result list of class \code{nonparam_result}.
#'
#' @param statistic  Named numeric. The test statistic.
#' @param p_value    Numeric. The p-value.
#' @param method     Character. Human-readable name of the test.
#' @param alternative Character or NULL. Direction of the alternative hypothesis.
#' @param data_name  Character. Description of the data used.
#' @param extras     Named list of any additional fields (optional).
#'
#' @return A list of class \code{nonparam_result}.
#' @keywords internal
new_result <- function(statistic, p_value, method,
                       alternative = NULL, data_name = NULL,
                       extras = list()) {
  structure(
    c(
      list(
        statistic  = statistic,
        p_value    = p_value,
        method     = method,
        alternative = alternative,
        data_name  = data_name
      ),
      extras
    ),
    class = "nonparam_result"
  )
}

#' Print method for nonparam_result
#'
#' @description Prints a formatted summary of a non-parametric test result,
#'   mirroring the style of base-R \code{htest} objects.
#'
#' @param x   A \code{nonparam_result} object.
#' @param ... Further arguments passed to or from other methods (unused).
#'
#' @return Invisibly returns \code{x}.
#' @export
#'
#' @examples
#' res <- wilcoxon_rank_sum(c(1,2,3,4), c(5,6,7,8))
#' print(res)
print.nonparam_result <- function(x, ...) {
  cat("\n\t", x$method, "\n\n", sep = "")
  if (!is.null(x$data_name))
    cat("data: ", x$data_name, "\n", sep = "")
  cat(names(x$statistic), " = ", round(x$statistic, 4),
      ",  p-value = ", format.pval(x$p_value, digits = 4), "\n", sep = "")
  if (!is.null(x$alternative))
    cat("alternative hypothesis: ", x$alternative, "\n", sep = "")
  if (!is.null(x$estimate)) {
    cat("sample estimates:\n")
    cat(" ", names(x$estimate), " \n")
    cat("  ", round(x$estimate, 6), "\n")
  }
  invisible(x)
}
