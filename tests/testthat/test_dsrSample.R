# Tests "dsrSample", "plTransform", "DSMfun" and "crossingDSM" functions
context("Sampled combination of DSMs")
library(dst)
# exact normalized combination on a small frame, focal sets coded as bit masks
exactComb <- function(sets, masses, size) {
  cur <- c(1)
  names(cur) <- as.character(2^size - 1)
  for (k in seq_along(sets)) {
    new <- numeric(0)
    for (a in names(cur)) {
      for (j in seq_along(sets[[k]])) {
        key <- as.character(bitwAnd(as.integer(a), sets[[k]][j]))
        val <- cur[[a]] * masses[[k]][j]
        new[key] <- if (is.na(new[key])) val else new[key] + val
      }
    }
    cur <- new
  }
  # the masses of the non-empty sets are kept unnormalized: 1 - con can underflow
  ne <- cur[names(cur) != "0"]
  list(log1mcon = log(sum(ne)), m = ne / sum(ne))
}
test_that("dsrSample", {
  # Fine-mapping example: Y_1 = 1, X_1 = (1,1,0); Y_2 = 0, X_2 = (1,0,0)
  r1 <- crossingDSM(y = 1, x = c(1, 1, 0), rho = 0.5)
  r2 <- crossingDSM(y = 0, x = c(1, 0, 0), rho = 0.5)
  # T1 inputs must be DSMs defined on the same frame
  expect_error(dsrSample(list(1, 2)), "Input not of class DSMspec or DSMfun.")
  expect_error(dsrSample(list(r1, crossingDSM(1, c(1, 0), 0.5))), "Nb of elements of the SSRs of the DSMs not equal.")
  expect_error(dsrSample(list(r1, r2), anchor = c(1, 0, 0)), "Parameter anchor must be positive where the contour function of the combination is positive.")
  # T2 the plausibility transformation is exact
  pt <- plTransform(list(r1, r2))
  expect_equal(as.vector(pt), c(0.25, 0.5, 0.25))
  expect_equal(names(pt), c("X1", "X2", "X3"))
  # T3 anchor method: 0.25 on each of X2, X1 + X2, X2 + X3 and the frame, no conflict
  set.seed(101)
  z <- dsrSample(list(r1, r2), n = 20000)
  expect_s3_class(z, "DSMspec")
  expect_equal(rownames(z$tt), c("X2", "X1 + X2", "X2 + X3", "frame"))
  expect_equal(as.vector(z$spec[, 2]), rep(0.25, 4), tolerance = 0.02)
  expect_equal(sum(z$spec[, 2]), 1)
  expect_lt(abs(attr(z, "con")), 0.02)
  expect_gt(attr(z, "ess"), 10000)
  expect_true(all(abs(z$spec[, 2] - 0.25) < 4 * attr(z, "se")))
  # T4 naive method gives the same answer
  zn <- dsrSample(list(r1, r2), n = 20000, method = "naive")
  expect_equal(as.vector(zn$spec[order(rownames(zn$spec)), 2]), rep(0.25, 4), tolerance = 0.02)
  expect_equal(attr(zn, "con"), 0)
  # T5 existing functions work on the result
  bp <- suppressWarnings(DSA(z))
  expect_equal(as.vector(bp[, "p"]), c(0.25, 0.5, 0.5, 1), tolerance = 0.03)
  ptz <- suppressWarnings(PT(z))
  expect_equal(as.vector(ptz[, "trplau"]), as.vector(pt), tolerance = 0.02)
})
test_that("dsrSample against exact combination of tables", {
  ss <- suppressWarnings(SSR(varnames = "Z", idvar = 1, size = 4, cnames = c("a", "b", "c", "d")))
  t1 <- suppressWarnings(DSM(matrix(c(1,0,0,0, 0,1,1,0, 1,1,1,1), ncol = 4, byrow = TRUE), c(0.6, 0.3, 0.1), ssr = ss))
  t2 <- suppressWarnings(DSM(matrix(c(0,0,1,1, 0,1,0,1, 1,1,1,1), ncol = 4, byrow = TRUE), c(0.7, 0.25, 0.05), ssr = ss))
  t3 <- suppressWarnings(DSM(matrix(c(0,1,0,0, 1,0,1,1, 1,1,1,1), ncol = 4, byrow = TRUE), c(0.5, 0.3, 0.2), ssr = ss))
  ex <- suppressWarnings(normalize(DSC(DSC(t1, t2), t3)))
  exm <- ex$spec[, 2]
  names(exm) <- rownames(ex$tt)
  for (method in c("anchor", "naive")) {
    set.seed(202)
    s <- dsrSample(list(t1, t2, t3), n = 40000, method = method)
    sm <- s$spec[, 2]
    expect_equal(sort(names(sm)), sort(names(exm)))
    expect_equal(as.vector(sm[names(exm)]), as.vector(exm), tolerance = 0.03)
    expect_equal(s$con, ex$con, tolerance = 0.02)
  }
  # a user-supplied anchor distribution
  set.seed(203)
  s <- dsrSample(list(t1, t2, t3), n = 40000, anchor = c(0.1, 0.2, 0.3, 0.4))
  expect_equal(as.vector(s$spec[names(exm), 2]), as.vector(exm), tolerance = 0.03)
  expect_equal(s$con, ex$con, tolerance = 0.02)
  # plausibility transformation
  expect_equal(as.vector(plTransform(list(t1, t2, t3))), as.vector(suppressWarnings(PT(ex))[, "trplau"]))
})
test_that("dsrSample with conflict close to 1", {
  # 60 individuals, 3 SNPs, rho = 0.99: SNP 2 crosses for 50 of them, SNP 1 for 30, SNP 3 for 20
  set.seed(303)
  rho <- 0.99
  X <- cbind(c(rep(1, 30), rep(0, 30)), c(rep(1, 50), rep(0, 10)), c(rep(0, 40), rep(1, 20)))
  x <- lapply(1:60, function(i) { crossingDSM(y = 1, x = X[i, ], rho = rho) })
  sets <- lapply(1:60, function(i) { c(sum(2^(which(X[i, ] == 1) - 1)), 7) })
  ex <- exactComb(sets, rep(list(c(rho, 1 - rho)), 60), 3)
  expect_lt(ex$log1mcon, log(1e-15))
  z <- dsrSample(x, n = 20000)
  expect_gt(attr(z, "ess"), 1000)
  # the conflict is reported on the log scale
  expect_equal(attr(z, "log1mcon"), ex$log1mcon, tolerance = 0.01)
  expect_equal(z$con, 1)
  exm <- ex$m[ex$m > 1e-3]
  for (key in names(exm)) {
    row <- which(apply(z$tt, 1, function(a) { sum(2^(which(a == 1) - 1)) }) == as.integer(key))
    expect_equal(as.vector(z$spec[row, 2]), as.vector(exm[key]), tolerance = 0.05)
  }
  # the naive method cannot work here
  expect_error(dsrSample(x, n = 1000, method = "naive"), "All the draws are in conflict.")
})
test_that("dsrSample with a target variable", {
  # two DSMs on the product space of two variables
  vn <- list(RdWorks = c("Wy", "Wn"), Rain = c("Ry", "Rn"))
  info <- matrix(c(4, 5, 2, 2), ncol = 2, dimnames = list(NULL, c("varnb", "size")))
  mk <- function(tt, m) {
    colnames(tt) <- c("Wy Ry", "Wy Rn", "Wn Ry", "Wn Rn")
    rownames(tt) <- nameRows(tt)
    z <- list(con = 0, tt = tt, spec = cbind(specnb = 1:nrow(tt), mass = m), infovar = info, varnames = names(vn), valuenames = vn, inforel = matrix(c(1, 2), ncol = 2, dimnames = list(NULL, c("relnb", "depth"))))
    class(z) <- c("list", "DSMspec", "bcaspec")
    z
  }
  a <- mk(matrix(c(1,0,0,1, 1,1,0,0, 1,1,1,1), ncol = 4, byrow = TRUE), c(0.5, 0.3, 0.2))
  b <- mk(matrix(c(0,1,1,1, 1,0,1,0, 1,1,1,1), ncol = 4, byrow = TRUE), c(0.4, 0.4, 0.2))
  ab <- suppressWarnings(normalize(DSC(a, b)))
  for (v in c(4, 5)) {
    ex <- suppressWarnings(dproj(ab, xnb = setdiff(c(4, 5), v)))
    exm <- ex$spec[, 2]
    names(exm) <- rownames(ex$tt)
    set.seed(404)
    s <- dsrSample(list(a, b), n = 40000, target = v)
    expect_equal(colnames(s$tt), colnames(ex$tt))
    expect_equal(as.vector(s$infovar), as.vector(ex$infovar))
    sm <- s$spec[, 2]
    sm <- sm[sm > 0]
    expect_equal(sort(names(sm)), sort(names(exm[exm > 0])))
    expect_equal(as.vector(sm[names(exm[exm > 0])]), as.vector(exm[exm > 0]), tolerance = 0.03)
  }
  expect_error(dsrSample(list(a, b), n = 10, target = 9), "Invalid variable number.")
})
