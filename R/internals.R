# Internal helpers for the DIVA algorithm.
# These functions are not exported. They are faithful ports of the reference
# implementation accompanying Albano and Romano (2026), rewritten to depend on
# base R only (besides ConsRank).

# Approximate equality, replacing dplyr::near.
.near <- function(x, y, tol = .Machine$double.eps^0.5) {
  abs(x - y) < tol
}

# Upper triangle (column-major, no diagonal), replacing gdata::upperTriangle.
.upper <- function(m) {
  m[upper.tri(m)]
}

# All binary vectors of length k, replacing gtools::permutations(2, k) - 1.
.bin_grid <- function(k) {
  as.matrix(expand.grid(rep(list(c(0, 1)), k)))
}

# Hamming-type distance between the rows of two approval matrices.
# With a single argument the within-set distance matrix is returned.
.binary_dist <- function(x, y = NULL) {
  if (is.null(y)) {
    n <- nrow(x)
    kx <- matrix(0, n, n)
    idx <- which(upper.tri(kx, diag = TRUE), arr.ind = TRUE)
    for (j in seq_len(nrow(idx))) {
      a <- idx[j, 1]
      b <- idx[j, 2]
      kx[a, b] <- kx[b, a] <- sum(abs(x[a, ] - x[b, ]))
    }
    kx
  } else {
    if (is.numeric(x) && !is.matrix(x)) x <- matrix(x, ncol = length(x))
    if (is.numeric(y) && !is.matrix(y)) y <- matrix(y, ncol = length(y))
    nx <- nrow(x)
    ny <- nrow(y)
    kx <- matrix(NA_real_, nx, ny)
    for (i in seq_len(nx)) {
      for (k in seq_len(ny)) {
        kx[i, k] <- sum(abs(x[i, ] - y[k, ]))
      }
    }
    kx
  }
}

# Score matrix of a (weak) ranking: entry (i, j) is 1 if i is preferred to j,
# -1 if j is preferred to i, 0.5 if tied, 0 on the diagonal.
.score_rank <- function(x) {
  nm <- names(x)
  x <- as.numeric(unlist(x))
  n <- length(x)
  sm <- matrix(0, n, n, dimnames = list(nm, nm))
  for (j in seq_len(n)) {
    ind <- setdiff(seq_len(n), j)
    sm[j, ind] <- sign(x[j] - x[ind])
  }
  idn <- is.na(sm)
  sm <- -sm
  sm[idn] <- 0
  sm[sm == 0] <- 0.5
  diag(sm) <- 0
  sm
}

# Score matrix of an approval vector (1 approved, 0 not approved).
.score_approval <- function(x) {
  nm <- names(x)
  x <- as.numeric(unlist(x))
  n <- length(x)
  sm <- matrix(0, n, n, dimnames = list(nm, nm))
  for (j in seq_len(n)) {
    ind <- setdiff(seq_len(n), j)
    sm[j, ind] <- sign(x[j] - x[ind])
  }
  idn <- is.na(sm)
  sm[idn] <- 0
  sm[sm == 0] <- 0.5
  diag(sm) <- 0
  sm
}

# Check the concordance of the upper triangles of a ranking score matrix (x)
# and an approval score matrix (y), i.e. the preference-approval consistency.
.is_concordant <- function(x, y) {
  logic <- rep(NA, length(x))
  for (i in seq_along(x)) {
    if (x[i] == 1)   logic[i] <- (y[i] >= 0.5)
    if (x[i] == 0.5) logic[i] <- (y[i] == 0.5)
    if (x[i] == -1)  logic[i] <- (y[i] <= 0.5)
  }
  all(logic)
}

# Consensus building block used by DIVA: given the ranking component X and an
# approval vector x_a, build the admissible consensus preference-approval(s) by
# solving the consensus ranking separately within the approved and the
# non-approved alternatives.
.pa_consensus <- function(X, x_a, algorithm = "quick") {
  if (is.null(colnames(X))) colnames(X) <- paste("V", seq_len(ncol(X)), sep = "")

  if (length(names(table(x_a))) != 2) {
    cr_1 <- as.data.frame((consrank(X, algorithm = algorithm, ps = FALSE)$Consensus))
    cr_0 <- NULL
  } else {
    x_a1 <- which(x_a == 1)
    x_a0 <- which(x_a == 0)

    if (length(x_a1) == 1) {
      cr_1 <- as.data.frame(1)
      colnames(cr_1) <- colnames(X)[x_a1]
    } else {
      x1 <- reordering(as.matrix(X[, x_a1]))
      if (length(x_a1) == 2) {
        cr_1 <- as.data.frame(matrix(rank(colSums(x1), ties.method = "min"), nrow = 1))
        colnames(cr_1) <- colnames(X)[x_a1]
      } else {
        cr_1 <- as.data.frame((consrank(x1, algorithm = algorithm, ps = FALSE)$Consensus))
      }
    }

    if (length(x_a0) == 1) {
      cr_0 <- as.data.frame(1)
      colnames(cr_0) <- colnames(X)[x_a0]
    } else {
      x0 <- reordering(as.matrix(X[, x_a0]))
      if (length(x_a0) == 2) {
        cr_0 <- as.data.frame(matrix(rank(colSums(x0), ties.method = "min"), nrow = 1))
        colnames(cr_0) <- colnames(X)[x_a0]
      } else {
        cr_0 <- as.data.frame((consrank(x0, algorithm = algorithm, ps = FALSE)$Consensus))
      }
    }
  }

  if (!is.null(cr_0)) {
    Consensus <- data.frame(matrix(NA, nrow = nrow(cr_1) * nrow(cr_0),
                                   ncol = ncol(X) + length(x_a)))
    colnames(Consensus) <- paste("V", seq_len(ncol(Consensus)), sep = "")
    count <- 1
    for (i in seq_len(nrow(cr_1))) {
      for (j in seq_len(nrow(cr_0))) {
        cr <- unlist(c(cr_1[i, ], cr_0[j, ] + length(x_a1)))
        names(cr) <- c(colnames(cr_1), colnames(cr_0))
        cr <- reordering(matrix(cr[colnames(X)], ncol = ncol(X)))
        cr <- unlist(as.data.frame(cr))
        Consensus[count, ] <- c(cr, x_a)
        count <- count + 1
      }
    }
  } else {
    Consensus <- data.frame(matrix(NA, nrow = nrow(cr_1), ncol = ncol(X) + length(x_a)))
    names(Consensus) <- paste("V", seq_len(ncol(Consensus)), sep = "")
    Consensus[, seq_len(ncol(cr_1))] <- cr_1
    Consensus[, (ncol(cr_1) + 1):ncol(Consensus)] <- x_a
  }

  list(Consensus = Consensus)
}
