#' TheOrdinals: Aggregation and Consensus Methods for Preference-Approvals
#'
#' Tools for aggregating ordinal preference data into a group consensus. The
#' current release implements DIVA (Divide and Conquer for Preference-Approvals),
#' a distance-based aggregation method for preference-approvals. The package is
#' organised so that further methods for ordinal preference data can be added in
#' future releases.
#'
#' @section Preference-approvals:
#' A preference-approval is a pair \eqn{(\pi, A)} where \eqn{\pi} is a (weak)
#' ranking of \eqn{n} alternatives and \eqn{A} is the subset of approved
#' alternatives, subject to a consistency condition linking the two components
#' (Definition 1 of Albano and Romano, 2026). Throughout the package a set of
#' \eqn{m} preference-approvals is stored as a numeric matrix with \eqn{2n}
#' columns: the first \eqn{n} columns hold the ranking (positions, with ties
#' allowed) and the last \eqn{n} columns hold the approval indicators
#' (\code{1} approved, \code{0} not approved).
#'
#' @section Main functions:
#' \describe{
#'   \item{\code{\link{diva}}}{Compute the DIVA consensus preference-approval.}
#'   \item{\code{\link{diva_sensitivity}}}{Average consensus distance over a grid
#'     of the weighting parameter \code{lambda}.}
#'   \item{\code{\link{pref_dist}}}{Distance between preference-approvals.}
#'   \item{\code{\link{find_approval}}}{Admissible approvals of a ranking.}
#'   \item{\code{\link{pa_universe}}}{Universe of preference-approvals on
#'     \code{n} alternatives.}
#'   \item{\code{\link{is_consistent}}}{Check the preference-approval
#'     consistency condition.}
#' }
#'
#' @references
#' Albano, A. and Romano, M. (2026). A distance-based aggregation method for
#' finding consensus in preference-approvals. \emph{Advances in Data Analysis
#' and Classification}. \doi{10.1007/s11634-025-00663-4}
#'
#' Erdamar, B., Garcia-Lapresta, J. L., Perez-Roman, D. and Sanver, M. R.
#' (2014). Measuring consensus in a preference-approval context.
#' \emph{Mathematical Social Sciences}, 39-46.
#' \doi{10.1016/j.mathsocsci.2013.10.005}
#'
#' @keywords internal
#' @importFrom ConsRank consrank kemenyd reordering univranks
"_PACKAGE"
