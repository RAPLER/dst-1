# Tests "belSet" and "minBelSet" functions
context("Sets chosen from a belief function")
library(dst)
test_that("belSet", {
  skip_if_not_installed("lpSolve")
  # Fine-mapping example: Y_1 = 1, X_1 = (1,1,0); Y_2 = 0, X_2 = (1,0,0), rho = 0.5
  ss_Z <- suppressWarnings(SSR(varnames = "Z", idvar = 1, size = 3, cnames = c("X1", "X2", "X3")))
  t1 <- suppressWarnings(DSM(tt = matrix(c(1,1,0,1,1,1), ncol = 3, byrow = TRUE), m = c(0.5, 0.5), ssr = ss_Z))
  t2 <- suppressWarnings(DSM(tt = matrix(c(0,1,1,1,1,1), ncol = 3, byrow = TRUE), m = c(0.5, 0.5), ssr = ss_Z))
  z <- suppressWarnings(normalize(DSC(t1, t2)))
  # T1 checks
  expect_error(belSet(1, k = 0.1), "Input argument not of class DSMspec.")
  expect_error(belSet(z, k = 0), "Parameter k must be a positive number.")
  expect_error(minBelSet(z, level = 2), "Parameter level must be a number of the interval")
  # T2 the loss-minimising set agrees with the enumeration of all subsets
  tt <- z$tt > 0
  m <- z$spec[, 2]
  subsets <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), 3)))
  bel <- apply(subsets, 1, function(s) { sum(m[tt %*% (!s) == 0]) })
  for (k in c(0.05, 0.2, 0.26, 0.4, 0.6)) {
    r <- belSet(z, k = k)
    loss <- k * rowSums(subsets) + 1 - bel
    expect_equal(r$loss, min(loss))
    expect_equal(r$loss, k * r$size + 1 - r$bel)
  }
  expect_equal(belSet(z, k = 0.2)$set, c("X1", "X2", "X3"))
  expect_equal(belSet(z, k = 0.6)$size, 0)
  # T3 smallest set with a given belief
  r <- minBelSet(z, level = 0.25)
  expect_equal(r$set, "X2")
  expect_equal(r$bel, 0.25)
  r <- minBelSet(z, level = 0.5)
  expect_equal(r$size, 2)
  expect_equal(r$bel, 0.5)
  expect_true("X2" %in% r$set)
  expect_equal(minBelSet(z, level = 0.51)$size, 3)
  expect_equal(minBelSet(z, level = 1)$bel, 1)
  for (level in c(0.1, 0.3, 0.6, 0.9)) {
    expect_equal(minBelSet(z, level = level)$size, min(rowSums(subsets)[bel >= level - 1e-9]))
  }
})
