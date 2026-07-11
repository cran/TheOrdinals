test_that("is_consistent matches the preference-approval definition", {
  expect_true(is_consistent(c(1, 2, 3, 4), c(1, 1, 0, 0)))
  expect_true(is_consistent(c(1, 2, 3, 4), c(1, 1, 1, 1)))
  expect_true(is_consistent(c(1, 2, 3, 4), c(0, 0, 0, 0)))
  # an unapproved alternative ranked above an approved one is inadmissible
  expect_false(is_consistent(c(1, 2, 3, 4), c(0, 1, 0, 0)))
  expect_error(is_consistent(c(1, 2, 3), c(1, 0)))
})

test_that("find_approval returns only admissible approvals", {
  fa <- find_approval(c(1, 2, 3, 4))
  expect_equal(ncol(fa), 8)
  expect_equal(nrow(fa), 5) # buckets + 1
  for (i in seq_len(nrow(fa))) {
    rk <- as.numeric(fa[i, 1:4])
    ap <- as.numeric(fa[i, 5:8])
    expect_true(is_consistent(rk, ap))
  }
})

test_that("pa_universe enumerates the universe and is consistent", {
  u <- pa_universe(3)
  expect_equal(ncol(u), 6)
  expect_gt(nrow(u), 0)
  ok <- vapply(seq_len(nrow(u)), function(i) {
    is_consistent(as.numeric(u[i, 1:3]), as.numeric(u[i, 4:6]))
  }, logical(1))
  expect_true(all(ok))
})

test_that("pref_dist is symmetric, zero on the diagonal and respects bounds", {
  x <- rbind(
    c(1, 2, 3, 4, 1, 1, 0, 0),
    c(2, 1, 3, 4, 1, 0, 0, 0),
    c(1, 2, 4, 3, 1, 1, 0, 0)
  )
  d <- pref_dist(x)
  expect_equal(dim(d), c(3, 3))
  expect_equal(unname(diag(d)), rep(0, 3))
  expect_equal(unname(d), unname(t(d)))
  expect_true(all(d >= 0 & d <= 1))
  expect_error(pref_dist(x, lambda = 2))
})

test_that("diva returns an admissible consensus", {
  x <- rbind(
    c(1, 2, 3, 4, 1, 1, 0, 0),
    c(2, 1, 3, 4, 1, 0, 0, 0),
    c(1, 2, 4, 3, 1, 1, 0, 0),
    c(1, 3, 2, 4, 1, 1, 1, 0)
  )
  res <- diva(x, algorithm = "quick")
  expect_s3_class(res, "diva")
  expect_true(is.numeric(res$d_lambda))
  expect_length(res$d_lambda, 1)
  n <- ncol(res$consensus) / 2
  for (i in seq_len(nrow(res$consensus))) {
    rk <- as.numeric(res$consensus[i, 1:n])
    ap <- as.numeric(res$consensus[i, (n + 1):(2 * n)])
    expect_true(is_consistent(rk, ap))
  }
  # the achieved average distance must be the mean distance to the voters
  best <- res$consensus[1, ]
  expect_equal(res$d_lambda,
               mean(pref_dist(as.matrix(x), as.matrix(best), lambda = 0.5)),
               tolerance = 1e-8)
})

test_that("diva_sensitivity returns one distance per lambda", {
  x <- rbind(
    c(1, 2, 3, 4, 1, 1, 0, 0),
    c(2, 1, 3, 4, 1, 0, 0, 0),
    c(1, 2, 4, 3, 1, 1, 0, 0),
    c(1, 3, 2, 4, 1, 1, 1, 0)
  )
  s <- diva_sensitivity(x, lambda = seq(0, 1, by = 0.25))
  expect_length(s$d_lambda, 5)
  expect_true(all(s$d_lambda >= 0))
})
