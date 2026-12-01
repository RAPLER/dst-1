#' Exact plausibility transformation of a combination of DSMs
#'
#' The commonality function of a combination of independent DSMs by Dempster's rule is the product of their commonality functions. On a singleton, the commonality is the plausibility, so that the contour function of the combination is known exactly without doing the combination: \deqn{Pl(\{\theta\}) \propto \prod_k Pl_k(\{\theta\}).}{Pl({theta}) proportional to prod_k Pl_k({theta}).} Function \code{plTransform} computes this product on the log scale and normalizes it to a probability distribution on the singletons of the frame. No sampling and no enumeration of the focal sets of the combination is needed.
#' @details The result is the plausibility transformation (see \code{\link{PT}}) of the normalized combination of the DSMs. It is exact, and can be used as a check on the result of \code{\link{dsrSample}}.
#' @param x A DSM or a list of DSMs defined on the same frame. Each DSM is an object of class \code{DSMspec} (see \code{\link{DSM}}) or of class \code{DSMfun} (see \code{\link{DSMfun}}).
#' @return A named numeric vector: the probability distribution on the singletons of the frame. Two attributes are added: \itemize{
#'  \item \code{logpl} The unnormalized log contour function \eqn{\sum_k \log Pl_k(\{\theta\})}.
#'  \item \code{logsum} The log of the sum of the unnormalized contour function over the frame.
#'  }
#' @author Peiyuan Zhu
#' @export
#' @references Cobb, B. R. and Shenoy, P.P. (2006). On the plausibility transformation method for translating belief function models to probability models. Journal of Approximate Reasoning, 41(3), April 2006, 314--330.
#' @examples
#' # Fine-mapping example: Y_1 = 1, X_1 = (1,1,0); Y_2 = 0, X_2 = (1,0,0)
#' r1 <- crossingDSM(y = 1, x = c(1, 1, 0), rho = 0.5)
#' r2 <- crossingDSM(y = 0, x = c(1, 0, 0), rho = 0.5)
#' plTransform(list(r1, r2))
plTransform <- function(x) {
  x <- asDSMfunList(x)
  logpl <- Reduce("+", lapply(x, function(z) { z$logpl }))
  logsum <- logSumExp(logpl)
  if (!is.finite(logsum)) {
    stop("Total conflict: no element of the frame is plausible for all the DSMs.")
  }
  y <- exp(logpl - logsum)
  names(y) <- x[[1]]$cnames
  attr(y, "logpl") <- logpl
  attr(y, "logsum") <- logsum
  return(y)
}
