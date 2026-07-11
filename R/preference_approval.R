#' Admissible approvals of a ranking
#'
#' Given a (weak) ranking, enumerates the approval vectors that are consistent
#' with it, i.e. the approval boundaries that can be placed between consecutive
#' buckets of the ranking. The result combines the ranking with each admissible
#' approval, so that every row is a valid preference-approval.
#'
#' @param ranking A numeric vector with the positions of the alternatives in the
#'   ranking (ties allowed).
#'
#' @return A data frame with \eqn{2n} columns and \code{(buckets + 1)} rows,
#'   where \code{buckets} is the number of distinct positions in \code{ranking}.
#'   The first \eqn{n} columns repeat the ranking and the last \eqn{n} columns
#'   hold the admissible approval vectors (from "approve none" to "approve all").
#'
#' @seealso \code{\link{pa_universe}}, \code{\link{is_consistent}}
#' @examples
#' find_approval(c(1, 2, 2, 3))
#' @export
find_approval <- function(ranking) {
  x <- as.numeric(ranking)
  buckets <- length(table(x))
  approval <- matrix(0, nrow = buckets + 1, ncol = length(x))
  rnk <- matrix(x, nrow = buckets + 1, ncol = length(x), byrow = TRUE)
  wb <- sort(unique(x))
  for (i in seq_len(buckets)) {
    approval[i + 1, which(x <= wb[i])] <- 1
  }
  out <- cbind.data.frame(rnk, approval)
  colnames(out) <- paste("V", seq_len(2 * length(x)), sep = "")
  out
}

#' Universe of preference-approvals
#'
#' Generates the full set (universe) of preference-approvals on \code{n}
#' alternatives, by enumerating every weak order on \code{n} items (via
#' \code{\link[ConsRank]{univranks}}) and, for each, all the admissible approval
#' boundaries (via \code{\link{find_approval}}).
#'
#' @param n Number of alternatives. The size of the universe grows very quickly
#'   with \code{n}, so values beyond a handful are impractical.
#' @param verbose Logical; if \code{TRUE} a message reports the number of
#'   preference-approvals generated and the elapsed time. Defaults to
#'   \code{FALSE}.
#'
#' @return A data frame with \eqn{2n} columns, one row per preference-approval.
#'   The first \eqn{n} columns are the ranking component and the last \eqn{n} the
#'   approval component.
#'
#' @seealso \code{\link{find_approval}}, \code{\link{diva}}
#' @examples
#' u <- pa_universe(3)
#' head(u)
#' nrow(u)
#' @export
pa_universe <- function(n, verbose = FALSE) {
  start <- Sys.time()
  univ <- univranks(n)$Cuniv$R
  pa <- do.call(rbind.data.frame, apply(univ, 1, find_approval))
  colnames(pa) <- paste("V", seq_len(2 * n), sep = "")
  if (verbose) {
    message(sprintf("Generated %d preference-approvals in %.2f sec",
                    nrow(pa),
                    as.numeric(difftime(Sys.time(), start, units = "secs"))))
  }
  pa
}

#' Preference-approval consistency check
#'
#' Checks whether a ranking and an approval vector form an admissible
#' preference-approval, i.e. whether they satisfy the consistency condition of
#' Definition 1 in Albano and Romano (2026): approved alternatives must be
#' ranked above unapproved ones, and tied alternatives must share the same
#' approval status.
#'
#' @param ranking A numeric vector with the positions of the alternatives in the
#'   ranking (ties allowed).
#' @param approval A numeric (0/1) vector of the same length as \code{ranking},
#'   with \code{1} for approved and \code{0} for unapproved alternatives.
#'
#' @return A single logical value: \code{TRUE} if the pair is a valid
#'   preference-approval, \code{FALSE} otherwise.
#'
#' @references
#' Albano, A. and Romano, M. (2026). A distance-based aggregation method for
#' finding consensus in preference-approvals. \emph{Advances in Data Analysis
#' and Classification}. \doi{10.1007/s11634-025-00663-4}
#'
#' @examples
#' is_consistent(c(1, 2, 3, 4), c(1, 1, 0, 0))
#' is_consistent(c(1, 2, 3, 4), c(0, 1, 0, 0))
#' @export
is_consistent <- function(ranking, approval) {
  ranking <- as.numeric(unlist(ranking))
  approval <- as.numeric(unlist(approval))
  if (length(ranking) != length(approval)) {
    stop("'ranking' and 'approval' must have the same length")
  }
  .is_concordant(.upper(.score_rank(ranking)), .upper(.score_approval(approval)))
}
