#' Unify unequal age intervals to a single width
#'
#' Internal helper shared by [leslie()], [ccm()] and [plot_pyr()]. Demographic
#' data often come with a first interval that is narrower than the rest, e.g.
#' `c(0, 1, 5, 10, ...)`, while these functions require intervals of equal
#' width. The helper picks the most frequent interval width, builds a regular
#' grid of lower bounds from it, and returns the mapping of every original age
#' onto that grid, so callers can aggregate their data with `rowsum()` or
#' `aggregate()`.
#'
#' Note that the first element of the grid is the lower bound of the *first*
#' interval (0 in the example above), not `agegroup - 1`: with `groups[1] > 0`,
#' [ages()] would map every age below it to `NA` and those ages would then be
#' silently dropped by the aggregation.
#'
#' @param age Numeric vector of lower age bounds, ascending.
#' @return `NULL` when the intervals are already of equal width. Otherwise a
#'   list with `newage`, the regular grid of lower bounds, and `map`, a vector
#'   as long as `age` giving the grid value each original age falls into.
#' @noRd
.unify_ages <- function(age) {
  d <- diff(age)
  if (length(unique(d)) <= 1) {
    return(NULL)
  }
  ux <- unique(d)
  agegroup <- ux[which.max(tabulate(match(d, ux)))]
  newage <- seq(min(age), max(age), agegroup)
  list(
    newage = newage,
    map = demor::ages(x = age, groups = newage, char = FALSE)
  )
}
