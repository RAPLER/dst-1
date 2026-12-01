#' Approximate combination of several DSMs by sampling
#'
#' Combining \eqn{K} independent DSMs by Dempster's rule is the intersection of \eqn{K} independent random sets: draw one focal set from each DSM, intersect them, and discard the draw if the intersection is empty. The exact combination (functions \code{\link{DSC}} and \code{\link{normalize}}) enumerates all the intersections, and the number of focal sets can explode. Function \code{dsrSample} samples the normalized combination instead of enumerating it, and returns an ordinary DSM with estimated masses, so that the other functions of the package (\code{\link{DSA}}, \code{\link{PT}}, \code{\link{tabresul}}, ...) work on the result unchanged.
#' @details Two methods are available. \itemize{
#'  \item \code{"anchor"} (default). First, an element \eqn{\theta} of the frame, the anchor, is drawn with probability proportional to \eqn{\prod_k Pl_k(\{\theta\})}, the contour function of the combination (see \code{\link{plTransform}}). Then a focal set \eqn{A_k} is drawn from each DSM conditionally on containing \eqn{\theta}, i.e. with probability \eqn{m_k(A_k)/Pl_k(\{\theta\})}. The intersection \eqn{A} of the \eqn{A_k} contains \eqn{\theta}, so it is never empty and no draw is rejected: a conflict close to 1 costs nothing. The draw receives the importance weight \eqn{1/|A|}. With a user-supplied anchor distribution \eqn{q}, the weight is \eqn{1/\sum_{\theta \in A} q(\theta)/\prod_k Pl_k(\{\theta\})}. The mean of the unnormalized weights is an unbiased estimate of \eqn{1 - \kappa}, where \eqn{\kappa} is the conflict; it is computed on the log scale.
#'  \item \code{"naive"}. The focal sets are drawn independently from each DSM and the empty intersections are rejected. The acceptance rate is \eqn{1 - \kappa}, so this method fails when the conflict is high. It is provided mostly as a check.
#'  }
#' The quality of the approximation is reported by the effective sample size (\code{ess}). A small value relative to \code{n} means that the result should not be trusted.
#'
#' The frame must be small enough to store the contour function (one number per element of the frame) and \code{n} focal sets as rows of a logical matrix.
#' @param x A list of DSMs defined on the same frame. Each DSM is an object of class \code{DSMspec} (see \code{\link{DSM}}) or of class \code{DSMfun} (see \code{\link{DSMfun}}, \code{\link{crossingDSM}}).
#' @param n The number of draws.
#' @param method The sampling method: \code{"anchor"} (default) or \code{"naive"}. See Details.
#' @param target Optional. When the DSMs are defined on a product space, the identification numbers of the variables to keep. Each sampled focal set is projected on the product space of these variables as it is drawn. This is the same operation as \code{\link{dproj}}.
#' @param anchor Optional, for method \code{"anchor"} only. A vector of probabilities on the frame, used to draw the anchor. It must be positive where the contour function of the combination is positive. The default is the normalized contour function of the combination.
#' @param varnames A character string to name the resulting variable. The name of the variable of the first DSM if omitted.
#' @return An object of class \code{DSMspec}, the estimate of the normalized combination. The parameter \code{con} is the estimate of the conflict \eqn{\kappa}. These attributes are added: \itemize{
#'  \item \code{method} The sampling method used.
#'  \item \code{n} The number of draws.
#'  \item \code{ess} The effective sample size.
#'  \item \code{con} The estimate of the conflict \eqn{\kappa}.
#'  \item \code{log1mcon} The estimate of \eqn{\log(1 - \kappa)}. Use this when the conflict is close to 1.
#'  \item \code{se} The standard errors of the estimated masses, in the order of the rows of the \code{tt} matrix.
#'  \item \code{se_log1mcon} The standard error of \code{log1mcon}.
#'  }
#' @author Peiyuan Zhu
#' @export
#' @seealso \code{\link{plTransform}}, \code{\link{DSC}}, \code{\link{normalize}}
#' @references \itemize{
#'   \item Dempster, A., (2008). The Dempster–Shafer calculus for statisticians. International Journal of approximate reasoning, 48(2), 365-377.
#'   \item Wilson, N., (1991). A Monte-Carlo algorithm for Dempster-Shafer belief. Proceedings of the Seventh Conference on Uncertainty in Artificial Intelligence, 414-417.
#' }
#' @examples
#' # Fine-mapping example: Y_1 = 1, X_1 = (1,1,0); Y_2 = 0, X_2 = (1,0,0)
#' r1 <- crossingDSM(y = 1, x = c(1, 1, 0), rho = 0.5)
#' r2 <- crossingDSM(y = 0, x = c(1, 0, 0), rho = 0.5)
#' set.seed(1)
#' z <- dsrSample(list(r1, r2), n = 2000)
#' round(z$spec, 3)   # exact masses are 0.25 on X2, X1 + X2, X2 + X3 and the frame
#' attr(z, "ess")
#' # The same DSMs given as tables, and the exact result
#' ss_Z <- SSR(varnames = "Z", idvar = 1, size = 3, cnames = c("X1", "X2", "X3"))
#' t1 <- DSM(tt = matrix(c(1,1,0,1,1,1), ncol = 3, byrow = TRUE), m = c(0.5, 0.5), ssr = ss_Z)
#' t2 <- DSM(tt = matrix(c(0,1,1,1,1,1), ncol = 3, byrow = TRUE), m = c(0.5, 0.5), ssr = ss_Z)
#' normalize(DSC(t1, t2))$spec
#' dsrSample(list(t1, t2), n = 2000)$spec
dsrSample <- function(x, n = 1000, method = c("anchor", "naive"), target = NULL, anchor = NULL, varnames = NULL) {
  #
  # Local variables: K, size, logc, logq, theta, A, logr, logw, proj, key, ukey, w, mass, se
  # Functions calls: asDSMfunList, logSumExp, nameRows, DoSSnames, nameCols_prod
  #
  # 1. Checks
  #
  method <- match.arg(method)
  x <- asDSMfunList(x)
  K <- length(x)
  size <- x[[1]]$size
  if (!is.numeric(n) || length(n) != 1 || n < 1) {
    stop("Parameter n must be a positive number.")
  }
  n <- as.integer(n)
  if (!is.null(anchor) && method != "anchor") {
    stop("Parameter anchor is used with method = 'anchor' only.")
  }
  #
  # 2. Sampling
  #
  if (method == "anchor") {
    #
    # 2.1 Contour function of the combination (unnormalized, log scale)
    logc <- Reduce("+", lapply(x, function(z) { z$logpl }))
    logsum <- logSumExp(logc)
    if (!is.finite(logsum)) {
      stop("Total conflict: no element of the frame is plausible for all the DSMs.")
    }
    #
    # 2.2 Anchor distribution
    if (is.null(anchor)) {
      logq <- logc - logsum
    } else {
      if (!is.numeric(anchor) || length(anchor) != size || any(anchor < 0) || sum(anchor) <= 0) {
        stop("Parameter anchor must be a vector of non-negative numbers of length equal to the size of the frame.")
      }
      if (any(anchor[is.finite(logc)] == 0)) {
        stop("Parameter anchor must be positive where the contour function of the combination is positive.")
      }
      logq <- log(anchor / sum(anchor))
    }
    theta <- sample.int(size, n, replace = TRUE, prob = exp(logq))
    #
    # 2.3 Focal sets containing the anchor, and their intersection
    A <- matrix(TRUE, nrow = n, ncol = size)
    for (k in 1:K) {
      A <- A & x[[k]]$rfocal(n, theta)
    }
    #
    # 2.4 Importance weights: 1 / sum_{theta in A} q(theta)/c(theta)
    logr <- logq - logc
    logr[!is.finite(logc)] <- -Inf    # such elements never belong to A
    M <- max(logr)
    logw <- -(M + log(as.vector(A %*% exp(logr - M))))
    n_used <- n
  } else {
    #
    # 2.5 Naive method: independent draws, empty intersections rejected
    A <- matrix(TRUE, nrow = n, ncol = size)
    for (k in 1:K) {
      A <- A & x[[k]]$rfocal(n, NULL)
    }
    ok <- rowSums(A) > 0
    if (!any(ok)) {
      stop("All the draws are in conflict. Use method = 'anchor' or increase n.")
    }
    n_ok <- sum(ok)
    A <- A[ok, , drop = FALSE]
    logw <- rep(0, n_ok)
    n_used <- n
  }
  #
  # 3. Conflict, on the log scale, and effective sample size
  #
  w <- exp(logw - max(logw))
  ess <- sum(w)^2 / sum(w^2)
  if (method == "anchor") {
    log1mcon <- logSumExp(logw) - log(n_used)
    se_log1mcon <- stats::sd(w) / (sqrt(n_used) * mean(w))
  } else {
    log1mcon <- log(n_ok) - log(n_used)
    se_log1mcon <- sqrt((1 - n_ok / n_used) / n_ok)
  }
  if (is.na(se_log1mcon)) {
    se_log1mcon <- 0
  }
  con <- -expm1(log1mcon)
  con <- min(max(con, 0), 1)
  #
  # 4. Projection on the target variables (same operation as dproj)
  #
  infovar <- x[[1]]$infovar
  valuenames <- x[[1]]$valuenames
  cnames <- x[[1]]$cnames
  if (!is.null(target)) {
    varnb <- infovar[, 1]
    sizes <- infovar[, 2]
    nbvar <- length(varnb)
    if (nbvar < 2) {
      stop("Parameter target needs DSMs defined on a product space.")
    }
    if (prod(sizes) != size) {
      stop("Product of size of variables not equal to the size of the frame.")
    }
    keep <- which(varnb %in% target)
    if (length(keep) != length(target)) {
      stop("Invalid variable number.")
    }
    if (length(keep) < nbvar) {
      # Position of each column of the product space on each variable.
      # The last variable varies fastest (see matrixToMarray).
      pos <- as.matrix(expand.grid(lapply(sizes[nbvar:1], seq_len)))[, nbvar:1, drop = FALSE]
      # column of the reduced product space
      g <- rep(0, size)
      for (j in keep) {
        g <- g * sizes[j] + (pos[, j] - 1)
      }
      g <- g + 1
      proj <- matrix(0, nrow = size, ncol = prod(sizes[keep]))
      proj[cbind(1:size, g)] <- 1
      A <- (A %*% proj) > 0
      infovar <- infovar[keep, , drop = FALSE]
      valuenames <- valuenames[keep]
      cnames <- as.vector(nameCols_prod(valuenames, size = sizes[keep]))
      if (is.null(varnames) && length(keep) == 1) {
        varnames <- names(valuenames)
      }
    }
  }
  #
  # 5. Estimated masses: merge duplicate focal sets
  #
  nc <- ncol(A)
  key <- apply(A, 1, function(z) { paste(which(z), collapse = ",") })
  ukey <- unique(key)
  grp <- match(key, ukey)
  wn <- w / sum(w)
  mass <- as.vector(tapply(wn, factor(grp, levels = seq_along(ukey)), sum))
  # standard error of a self-normalized importance sampling estimate
  se <- sapply(seq_along(ukey), function(j) { sqrt(sum(wn^2 * ((grp == j) - mass[j])^2)) })
  tt <- A[match(ukey, key), , drop = FALSE]
  #
  # the frame is always the last row of the tt matrix
  card <- rowSums(tt)
  if (!any(card == nc)) {
    tt <- rbind(tt, rep(TRUE, nc))
    mass <- c(mass, 0)
    se <- c(se, 0)
    card <- c(card, nc)
  }
  sort_order <- order(card)
  tt <- tt[sort_order, , drop = FALSE] * 1
  mass <- mass[sort_order]
  se <- se[sort_order]
  colnames(tt) <- cnames
  rownames(tt) <- nameRows(tt)
  spec <- cbind(1:nrow(tt), mass)
  colnames(spec) <- c("specnb", "mass")
  rownames(spec) <- rownames(tt)
  names(se) <- rownames(tt)
  #
  # 6. Construction of the result
  #
  if (!is.null(varnames)) {
    if (length(varnames) != length(valuenames)) {
      stop("number of variable names  not equal to number of variables")
    }
    names(valuenames) <- varnames
  }
  varnames <- names(valuenames)
  inforel <- x[[1]]$inforel
  z <- list(con = con, tt = tt, spec = spec, infovar = infovar, varnames = varnames, valuenames = valuenames, ssnames = DoSSnames(tt), inforel = inforel, sort_order = 1:nrow(tt))
  class(z) <- append(class(z), c("DSMspec", "bcaspec"))
  attr(z, "method") <- method
  attr(z, "n") <- n_used
  attr(z, "ess") <- ess
  attr(z, "con") <- con
  attr(z, "log1mcon") <- log1mcon
  attr(z, "se") <- se
  attr(z, "se_log1mcon") <- se_log1mcon
  return(z)
}
