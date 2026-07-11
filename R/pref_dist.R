#' Distance between preference-approvals
#'
#' Computes the family of distances \eqn{d_\lambda} for preference-approvals
#' introduced by Erdamar et al. (2014), a convex combination of the (normalised)
#' Kemeny distance on the ranking component and the (normalised) Hamming distance
#' on the approval component.
#'
#' @param x A numeric matrix (or vector) of preference-approvals with \eqn{2n}
#'   columns: the first \eqn{n} columns are the ranking component and the last
#'   \eqn{n} columns are the approval component (see
#'   \code{\link{TheOrdinals-package}}).
#' @param y An optional second set of preference-approvals in the same format.
#'   If \code{NULL} (the default) the within-set distance matrix of \code{x} is
#'   returned.
#' @param lambda Weight in \eqn{[0, 1]} given to the ranking component; the
#'   approval component receives weight \code{1 - lambda}. Defaults to
#'   \code{0.5}.
#'
#' @return A numeric matrix of distances. When \code{y} is \code{NULL} it is the
#'   \code{nrow(x)} by \code{nrow(x)} matrix of pairwise distances; otherwise it
#'   is the \code{nrow(x)} by \code{nrow(y)} matrix of distances between the rows
#'   of \code{x} and the rows of \code{y}.
#'
#' @references
#' Erdamar, B., Garcia-Lapresta, J. L., Perez-Roman, D. and Sanver, M. R.
#' (2014). Measuring consensus in a preference-approval context.
#' \emph{Mathematical Social Sciences}, 39-46.
#' \doi{10.1016/j.mathsocsci.2013.10.005}
#'
#' @seealso \code{\link{diva}}
#' @examples
#' x <- rbind(
#'   c(1, 2, 3, 4, 1, 1, 0, 0),
#'   c(2, 1, 3, 4, 1, 0, 0, 0),
#'   c(1, 2, 4, 3, 1, 1, 0, 0)
#' )
#' pref_dist(x)
#' pref_dist(x, lambda = 0.8)
#' @export
pref_dist <- function(x, y = NULL, lambda = 0.5) {
  if (length(lambda) != 1 || is.na(lambda) || lambda < 0 || lambda > 1) {
    stop("'lambda' must be a single number in [0, 1]")
  }
  if (is.numeric(x) && !is.matrix(x)) x <- matrix(x, ncol = length(x))
  if (ncol(x) %% 2 != 0) stop("'x' must have an even number of columns (2n)")
  n <- ncol(x) / 2
  x_r <- x[, seq_len(n), drop = FALSE]
  x_a <- x[, (n + 1):ncol(x), drop = FALSE]

  if (is.null(y)) {
    y_r <- NULL
    y_a <- NULL
  } else {
    if (is.numeric(y) && !is.matrix(y)) y <- matrix(y, ncol = length(y))
    if (ncol(y) != ncol(x)) stop("'x' and 'y' must have the same number of columns")
    y_r <- y[, seq_len(n), drop = FALSE]
    y_a <- y[, (n + 1):ncol(y), drop = FALSE]
  }

  lambda * as.matrix(kemenyd(X = x_r, Y = y_r)) / (n * (n - 1)) +
    (1 - lambda) * .binary_dist(x = x_a, y = y_a) / n
}
