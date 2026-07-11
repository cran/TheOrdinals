#' DIVA consensus for preference-approvals
#'
#' Computes the DIVA (Divide and Conquer for Preference-Approvals) consensus of a
#' set of preference-approvals. The consensus is the preference-approval that
#' minimises the average distance \code{\link{pref_dist}} to the set of voters,
#' and it is guaranteed to be admissible (its ranking and approval components are
#' consistent).
#'
#' The algorithm first looks for a direct solution in which the consensus ranking
#' and the consensus approval are already compatible. If none exists, it explores
#' two branches: from the consensus ranking it derives admissible approvals
#' (\code{\link{find_approval}}), and from the consensus approval it derives
#' admissible rankings by solving the consensus separately within approved and
#' unapproved alternatives. The branch yielding the smaller average distance is
#' returned.
#'
#' @param x A numeric matrix of preference-approvals with \eqn{2n} columns: the
#'   first \eqn{n} columns are the ranking component and the last \eqn{n} columns
#'   the approval component (see \code{\link{TheOrdinals-package}}).
#' @param search Logical; if \code{TRUE}, when the average approval of some
#'   alternatives is exactly tied (\code{0.5}) all admissible approval
#'   completions are explored instead of breaking the tie deterministically.
#'   Defaults to \code{FALSE}.
#' @param algorithm Branch-and-bound or heuristic algorithm used by
#'   \code{\link[ConsRank]{consrank}} to find the consensus ranking. Defaults to
#'   \code{"quick"}; \code{"decor"} is exact for small \eqn{n}, and \code{"fast"}
#'   or any other algorithm accepted by \code{consrank} may also be used.
#' @param lambda Weight in \eqn{[0, 1]} given to the ranking component of the
#'   distance; the approval component receives weight \code{1 - lambda}.
#'   Defaults to \code{0.5}.
#' @param verbose Logical; if \code{TRUE} progress messages report which branch
#'   produced the solution. Defaults to \code{FALSE}.
#'
#' @return An object of class \code{"diva"}: a list with components
#'   \describe{
#'     \item{consensus}{Data frame with the consensus preference-approval(s); a
#'       ranking component followed by an approval component. More than one row is
#'       returned when several solutions are tied.}
#'     \item{d_lambda}{The minimised average distance.}
#'     \item{elapsed}{A \code{difftime} with the computing time.}
#'     \item{lambda, algorithm, search}{The arguments used.}
#'   }
#'
#' @references
#' Albano, A. and Romano, M. (2026). A distance-based aggregation method for
#' finding consensus in preference-approvals. \emph{Advances in Data Analysis
#' and Classification}. \doi{10.1007/s11634-025-00663-4}
#'
#' @seealso \code{\link{diva_sensitivity}}, \code{\link{pref_dist}}
#' @examples
#' x <- rbind(
#'   c(1, 2, 3, 4, 1, 1, 0, 0),
#'   c(2, 1, 3, 4, 1, 0, 0, 0),
#'   c(1, 2, 4, 3, 1, 1, 0, 0),
#'   c(1, 3, 2, 4, 1, 1, 1, 0)
#' )
#' res <- diva(x, algorithm = "quick")
#' res
#' res$d_lambda
#' @export
diva <- function(x, search = FALSE, algorithm = "quick", lambda = 0.5, verbose = FALSE) {
  x <- as.matrix(x)
  if (ncol(x) %% 2 != 0) stop("'x' must have an even number of columns (2n)")
  start <- Sys.time()
  m <- ncol(x) / 2
  x_r <- x[, seq_len(m)]
  x_a <- x[, (m + 1):ncol(x)]
  cr <- as.data.frame((consrank(x_r, algorithm = algorithm, ps = FALSE)$Consensus))
  amean <- apply(x_a, 2, mean)
  num <- sum(amean == 0.5)

  if (search & num > 0) {
    who <- which(amean == 0.5)
    dispo <- .bin_grid(num)
    cr2 <- matrix(rep(amean, 2^num), nrow = 2^num, ncol = m, byrow = TRUE)
    cr2[, who] <- dispo
    cr2 <- ifelse(cr2 > 0.5, 1, 0)
  } else {
    cr2 <- data.frame(t(ifelse(apply(x_a, 2, mean) > 0.5, 1, 0)))
  }

  check <- matrix(NA, nrow = nrow(cr), ncol = nrow(cr2))
  for (j in seq_len(nrow(cr2))) {
    for (i in seq_len(nrow(cr))) {
      check[i, j] <- .is_concordant(.upper(.score_rank(cr[i, ])),
                                    .upper(.score_approval(cr2[j, ])))
    }
  }

  if (any(check)) {
    if (verbose) message("Solution 0")
    select <- which(check == TRUE, arr.ind = TRUE)
    if (nrow(select) == 1) {
      candidati <- data.frame(matrix(c(as.numeric(cr[select[, 1], ]),
                                       as.numeric(cr2[select[, 2], ])), ncol = m * 2))
    } else {
      candidati <- data.frame(cr[select[, 1], ], cr2[select[, 2], ])
    }
    mat_dist <- pref_dist(as.matrix(x), as.matrix(candidati), lambda = lambda)
    md <- apply(mat_dist, 2, mean)
    Consensus <- candidati[.near(md, min(md)), ]
    D_lambda <- min(md)
  } else {
    if (verbose) message("Solution 1 (from ranking to approval)")
    approval <- apply(cr, 1, find_approval)
    candidati <- do.call(rbind.data.frame, approval)
    colnames(candidati) <- paste("V", seq_len(2 * m), sep = "")
    mat_dist <- pref_dist(as.matrix(x), as.matrix(candidati), lambda = lambda)
    md1 <- apply(mat_dist, 2, mean)
    Consensus_1 <- candidati[.near(md1, min(md1)), ]
    D_lambda_1 <- min(md1)

    if (verbose) message("Solution 2 (from approval to ranking)")
    c2 <- list()
    for (i in seq_len(nrow(cr2))) {
      c2[[i]] <- .pa_consensus(X = x_r, x_a = as.numeric(cr2[i, ]),
                               algorithm = algorithm)$Consensus
    }
    candidati2 <- do.call(rbind.data.frame, c2)
    colnames(candidati2) <- paste("V", seq_len(2 * m), sep = "")
    mat_dist2 <- pref_dist(as.matrix(x), as.matrix(candidati2), lambda = lambda)
    md2 <- apply(mat_dist2, 2, mean)
    Consensus_2 <- candidati2[.near(md2, min(md2)), ]
    D_lambda_2 <- min(md2)

    D_lambda <- min(D_lambda_1, D_lambda_2)
    if (.near(D_lambda_1, D_lambda_2)) {
      Consensus <- rbind(Consensus_1, Consensus_2)
    } else if (D_lambda_1 > D_lambda_2) {
      Consensus <- Consensus_2
    } else {
      Consensus <- Consensus_1
    }
  }

  out <- list(consensus = Consensus,
              d_lambda = D_lambda,
              elapsed = difftime(Sys.time(), start, units = "secs"),
              lambda = lambda,
              algorithm = algorithm,
              search = search)
  class(out) <- "diva"
  out
}

#' Sensitivity of the DIVA consensus to the weighting parameter
#'
#' Computes the minimised average distance of the DIVA consensus over a grid of
#' values of the weighting parameter \code{lambda}, which is useful to assess how
#' the relative weight of the ranking and approval components affects the
#' consensus. Unlike \code{\link{diva}}, only the achieved distance is returned,
#' not the consensus preference-approval itself.
#'
#' @inheritParams diva
#' @param algorithm Algorithm used by \code{\link[ConsRank]{consrank}}; defaults
#'   to \code{"quick"}, which is convenient for the repeated evaluations of a
#'   sensitivity analysis.
#' @param lambda Numeric vector of weights in \eqn{[0, 1]} at which to evaluate
#'   the consensus distance. Defaults to \code{seq(0, 1, by = 0.1)}.
#'
#' @return A list with components \code{d_lambda} (named numeric vector of the
#'   minimised average distances, one per value of \code{lambda}) and
#'   \code{lambda} (the grid used).
#'
#' @seealso \code{\link{diva}}
#' @examples
#' x <- rbind(
#'   c(1, 2, 3, 4, 1, 1, 0, 0),
#'   c(2, 1, 3, 4, 1, 0, 0, 0),
#'   c(1, 2, 4, 3, 1, 1, 0, 0),
#'   c(1, 3, 2, 4, 1, 1, 1, 0)
#' )
#' s <- diva_sensitivity(x)
#' s$d_lambda
#' @export
diva_sensitivity <- function(x, search = FALSE, algorithm = "quick",
                             lambda = seq(0, 1, by = 0.1), verbose = FALSE) {
  x <- as.matrix(x)
  if (ncol(x) %% 2 != 0) stop("'x' must have an even number of columns (2n)")
  m <- ncol(x) / 2
  x_r <- x[, seq_len(m)]
  x_a <- x[, (m + 1):ncol(x)]
  cr <- as.data.frame((consrank(x_r, algorithm = algorithm, ps = FALSE)$Consensus))
  amean <- apply(x_a, 2, mean)
  num <- sum(amean == 0.5)

  if (search & num > 0) {
    who <- which(amean == 0.5)
    dispo <- .bin_grid(num)
    cr2 <- matrix(rep(amean, 2^num), nrow = 2^num, ncol = m, byrow = TRUE)
    cr2[, who] <- dispo
    cr2 <- ifelse(cr2 > 0.5, 1, 0)
  } else {
    cr2 <- data.frame(t(ifelse(apply(x_a, 2, mean) > 0.5, 1, 0)))
  }

  check <- matrix(NA, nrow = nrow(cr), ncol = nrow(cr2))
  for (j in seq_len(nrow(cr2))) {
    for (i in seq_len(nrow(cr))) {
      check[i, j] <- .is_concordant(.upper(.score_rank(cr[i, ])),
                                    .upper(.score_approval(cr2[j, ])))
    }
  }

  min_mean_dist <- function(cand, lam) {
    md <- pref_dist(as.matrix(x), as.matrix(cand), lambda = lam)
    min(apply(md, 2, mean))
  }

  if (any(check)) {
    if (verbose) message("Solution 0")
    select <- which(check == TRUE, arr.ind = TRUE)
    if (nrow(select) == 1) {
      candidati <- data.frame(matrix(c(as.numeric(cr[select[, 1], ]),
                                       as.numeric(cr2[select[, 2], ])), ncol = m * 2))
    } else {
      candidati <- data.frame(cr[select[, 1], ], cr2[select[, 2], ])
      candidati <- candidati[1, ]
    }
    D_lambda_final <- vapply(lambda, function(l) min_mean_dist(candidati, l), numeric(1))
  } else {
    if (verbose) message("Solution 1 (from ranking to approval)")
    approval <- apply(cr, 1, find_approval)
    candidati <- do.call(rbind.data.frame, approval)
    colnames(candidati) <- paste("V", seq_len(2 * m), sep = "")
    D_lambda_1 <- vapply(lambda, function(l) min_mean_dist(candidati, l), numeric(1))

    if (verbose) message("Solution 2 (from approval to ranking)")
    c2 <- list()
    for (i in seq_len(nrow(cr2))) {
      c2[[i]] <- .pa_consensus(X = x_r, x_a = as.numeric(cr2[i, ]),
                               algorithm = algorithm)$Consensus
    }
    candidati2 <- do.call(rbind.data.frame, c2)
    colnames(candidati2) <- paste("V", seq_len(2 * m), sep = "")
    D_lambda_2 <- vapply(lambda, function(l) min_mean_dist(candidati2, l), numeric(1))

    D_lambda_final <- pmin(D_lambda_1, D_lambda_2)
  }

  names(D_lambda_final) <- lambda
  list(d_lambda = D_lambda_final, lambda = lambda)
}

#' @export
print.diva <- function(x, ...) {
  cat("DIVA consensus preference-approval\n")
  cat(sprintf("  algorithm: %s | lambda: %s | search: %s\n",
              x$algorithm, format(x$lambda), x$search))
  cat(sprintf("  average distance (D_lambda): %s\n", format(x$d_lambda, digits = 5)))
  cat(sprintf("  number of (tied) solutions: %d\n", nrow(x$consensus)))
  n <- ncol(x$consensus) / 2
  cat("  ranking component | approval component:\n")
  print(x$consensus)
  invisible(x)
}
