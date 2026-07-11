#' French Presidential Election (2002) preference-approvals
#'
#' Preference-approval data on the 15 candidates of the first round of the 2002
#' French presidential election, used as a real-data application in Albano and
#' Romano (2026). Each voter provides a ranking of the candidates together with
#' an approval of a subset of them. Only the admissible preference-approvals
#' (those whose ranking and approval are concordant) are retained.
#'
#' @format A numeric matrix with one row per voter and \code{30} columns. The
#'   first 15 columns are the ranking component (positions, ties allowed) and the
#'   last 15 columns the approval component (\code{1} approved, \code{0} not).
#'   Both blocks of columns are named after the candidates' surnames.
#'
#' @source Erdamar et al. (2014) and the replication material of Albano and
#'   Romano (2026); original survey data file \code{00029-00000001.dat}.
#'
#' @references
#' Albano, A. and Romano, M. (2026). A distance-based aggregation method for
#' finding consensus in preference-approvals. \emph{Advances in Data Analysis
#' and Classification}. \doi{10.1007/s11634-025-00663-4}
#'
#' @examples
#' data(french_election_2002)
#' dim(french_election_2002)
#' \donttest{
#' diva(french_election_2002, algorithm = "quick")
#' }
"french_election_2002"

#' Formula 1 World Championship (1950) preference-approvals
#'
#' Preference-approval data built from the 1950 Formula 1 World Championship: the
#' classification of each of the 7 Grands Prix is read as a ranking of the 81
#' drivers, and the top five finishers of each race are taken as approved. Used
#' as a real-data application in Albano and Romano (2026).
#'
#' @format A numeric matrix with 7 rows (Grands Prix) and \code{162} columns. The
#'   first 81 columns are the ranking component and the last 81 columns the
#'   approval component (\code{1} approved, \code{0} not). Both blocks are named
#'   after the drivers.
#'
#' @source PrefLib (\url{https://preflib.github.io/PrefLib-Jekyll/}); processed in the replication
#'   material of Albano and Romano (2026).
#'
#' @references
#' Albano, A. and Romano, M. (2026). A distance-based aggregation method for
#' finding consensus in preference-approvals. \emph{Advances in Data Analysis
#' and Classification}. \doi{10.1007/s11634-025-00663-4}
#'
#' @examples
#' data(formula1_1950)
#' dim(formula1_1950)
"formula1_1950"

#' Small synthetic universe of preference-approvals (n = 4)
#'
#' The complete universe of preference-approvals on four alternatives, generated
#' with \code{\link{pa_universe}}. Provided as a small, fast example for the
#' documentation and the tests.
#'
#' @format A numeric matrix with \code{8} columns. The first 4 columns are the
#'   ranking component and the last 4 columns the approval component.
#'
#' @seealso \code{\link{pa_universe}}
#' @examples
#' data(pa_small)
#' head(pa_small)
"pa_small"
