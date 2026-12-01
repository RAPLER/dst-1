#' Dempster-Shafer model specified by functions
#'
#' A DSM is usually stored as a table: a description matrix \code{tt} with one row per focal set and a vector of masses. On large frames the table can be too large to write down. Function \code{DSMfun} specifies a DSM on a finite frame \eqn{\Theta} by two ingredients instead: its contour function \eqn{Pl(\{\theta\})}, and a sampler of focal sets. This is the representation used by \code{\link{dsrSample}} and \code{\link{plTransform}}.
#' @details The sampler \code{rfocal(n, theta)} must return a logical matrix of \code{n} rows and \code{size} columns, each row being one focal set. \itemize{
#'  \item If \code{theta} is \code{NULL}, the rows are independent draws from the mass function \eqn{m}.
#'  \item If \code{theta} is an integer vector of length \code{n} (positions in the frame), row \code{i} is drawn from the mass function conditioned on containing \code{theta[i]}, i.e. with probability \eqn{m(A)/Pl(\{\theta_i\})} for \eqn{A \ni \theta_i}.
#'  }
#' @param size The number of elements of the frame \eqn{\Theta}.
#' @param pl A numeric vector of length \code{size}: the contour function \eqn{Pl(\{\theta\})} of the DSM, for each element of the frame.
#' @param rfocal A function \code{rfocal(n, theta = NULL)} drawing focal sets. See Details.
#' @param cnames A character vector of the names of the elements of the frame. Generated if omitted.
#' @param varnames The name of the variable. "v1" if omitted.
#' @param idvar The number given to the variable. 0 if omitted.
#' @param member Optional. A function \code{member(theta, A)} which returns \code{TRUE} if the element in position \code{theta} belongs to the focal set \code{A}. The default reads it from the logical vector \code{A}.
#' @return An object of class \code{DSMfun}.
#' @author Peiyuan Zhu
#' @export
#' @seealso \code{\link{crossingDSM}}, \code{\link{dsrSample}}, \code{\link{plTransform}}
#' @examples
#' # A simple support function on a frame of three elements:
#' # m({a, b}) = 0.5, m(frame) = 0.5
#' S <- c(TRUE, TRUE, FALSE)
#' x <- DSMfun(size = 3, pl = c(1, 1, 0.5),
#'   rfocal = function(n, theta = NULL) {
#'     pS <- if (is.null(theta)) rep(0.5, n) else ifelse(S[theta], 0.5, 0)
#'     drawS <- stats::runif(n) < pS
#'     tt <- matrix(TRUE, n, 3)
#'     tt[drawS, ] <- rep(S, each = sum(drawS))
#'     tt
#'   }, cnames = c("a", "b", "c"))
#' x$rfocal(4)
DSMfun <- function(size, pl, rfocal, cnames = NULL, varnames = "v1", idvar = 0, member = NULL) {
  #
  # 1. Checks
  #
  if (!is.numeric(size) || length(size) != 1 || size < 1) {
    stop("Parameter size must be a positive number.")
  }
  if (!is.numeric(pl) || length(pl) != size) {
    stop("Parameter pl must be a numeric vector of length equal to size.")
  }
  if (any(pl < 0) || any(pl > 1 + 1e-8)) {
    stop("Values of pl must lie in the interval [0,1].")
  }
  if (!is.function(rfocal)) {
    stop("Parameter rfocal must be a function.")
  }
  if (is.null(cnames)) {
    cnames <- paste("col", 1:size, sep = "")
  }
  if (length(cnames) != size || anyDuplicated(cnames) > 0) {
    stop("Parameter cnames must be a vector of distinct names of length equal to size.")
  }
  if (is.null(member)) {
    member <- function(theta, A) { as.logical(A[theta]) }
  }
  #
  # 2. Construction of the result
  #
  infovar <- matrix(c(idvar, size), ncol = 2, dimnames = list(NULL, c("varnb", "size")))
  valuenames <- list(cnames)
  names(valuenames) <- varnames
  y <- list(size = size, logpl = log(pl), rfocal = rfocal, member = member, cnames = cnames, infovar = infovar, varnames = varnames, valuenames = valuenames, inforel = matrix(c(0, 0), ncol = 2, dimnames = list(NULL, c("relnb", "depth"))))
  class(y) <- "DSMfun"
  return(y)
}
#' The crossing DSM of the fine-mapping problem
#'
#' For an individual \eqn{n} with observed trait \eqn{Y_n} and observed genotypes \eqn{X_n = (X_{n1}, \ldots, X_{nJ})}, the relation between \eqn{(Y_n, X_n)} and the variable \eqn{Z} (the position of the SNP of interest) is the DSM \deqn{m_R(\{(Y_n, X_n, Z): Y_n = X_{nZ}\}) = \rho, \quad m_R(\Omega) = 1 - \rho.}{m_R({(Y_n, X_n, Z): Y_n = X_nZ}) = rho, m_R(Omega) = 1 - rho.} Combined with the observed values of \eqn{Y_n} and \eqn{X_n} and projected on \eqn{Z}, it gives the mass \eqn{\rho} to the set \eqn{\{z: X_{nz} = Y_n\}} and the mass \eqn{1 - \rho} to the frame of \eqn{Z}. Function \code{crossingDSM} returns this DSM on \eqn{Z}, specified by functions (see \code{\link{DSMfun}}): the focal set is never tabulated, it is the predicate \code{x == y}.
#' @details If no SNP satisfies \eqn{X_{nz} = Y_n}, the mass \eqn{\rho} goes to the empty set: it is counted as conflict by \code{\link{dsrSample}}.
#' @param y The observed value \eqn{Y_n} (0 or 1) of the individual.
#' @param x The vector of observed values \eqn{X_n} of the individual, of length \eqn{J}.
#' @param rho The mass \eqn{\rho} given to the crossing set. A number of the interval \code{[0,1]}.
#' @param cnames A character vector of the names of the \eqn{J} positions. Taken from the names of \code{x} if present, generated otherwise.
#' @param varnames The name of the variable. "Z" if omitted.
#' @param idvar The number given to the variable. 0 if omitted.
#' @return An object of class \code{DSMfun}.
#' @author Peiyuan Zhu
#' @export
#' @seealso \code{\link{DSMfun}}, \code{\link{dsrSample}}, \code{\link{plTransform}}
#' @examples
#' # Two individuals, three SNPs: Y_1 = 1, X_1 = (1,1,0); Y_2 = 0, X_2 = (1,0,0)
#' r1 <- crossingDSM(y = 1, x = c(1, 1, 0), rho = 0.5)
#' r2 <- crossingDSM(y = 0, x = c(1, 0, 0), rho = 0.5)
#' exp(r1$logpl)   # contour function of the first individual
#' exp(r2$logpl)
#' plTransform(list(r1, r2))
crossingDSM <- function(y, x, rho, cnames = NULL, varnames = "Z", idvar = 0) {
  #
  # 1. Checks
  #
  if (length(y) != 1) {
    stop("Parameter y must be of length 1.")
  }
  if (!is.numeric(rho) || length(rho) != 1 || rho < 0 || rho > 1) {
    stop("Parameter rho must be a number of the interval [0,1].")
  }
  if (is.null(cnames)) {
    cnames <- names(x)
  }
  size <- length(x)
  if (is.null(cnames)) {
    cnames <- paste("X", 1:size, sep = "")
  }
  #
  # 2. The crossing set, as a predicate
  #
  S <- as.vector(x == y)
  rfocal <- function(n, theta = NULL) {
    # probability of drawing the crossing set S instead of the frame
    if (is.null(theta)) {
      pS <- rep(rho, n)
    } else {
      # given theta in S, both S and the frame contain theta;
      # given theta not in S, only the frame does
      pS <- ifelse(S[theta], rho, 0)
    }
    drawS <- stats::runif(n) < pS
    tt <- matrix(TRUE, nrow = n, ncol = size)
    if (any(drawS)) {
      tt[drawS, ] <- rep(S, each = sum(drawS))
    }
    return(tt)
  }
  pl <- ifelse(S, 1, 1 - rho)
  return(DSMfun(size = size, pl = pl, rfocal = rfocal, cnames = cnames, varnames = varnames, idvar = idvar))
}
#
# Internal: put a DSM of class DSMspec (table) or DSMfun in the functional form
# used by dsrSample and plTransform.
asDSMfun <- function(x) {
  if (inherits(x, "DSMfun")) {
    return(x)
  }
  if (!inherits(x, c("DSMspec", "bcaspec"))) {
    stop("Input not of class DSMspec or DSMfun.")
  }
  if (is.null(x$tt)) {
    if (is.null(x$ssnames)) {
      stop("No description matrix and no subsets names found.")
    }
    x$tt <- ttmatrix(x$ssnames)
  }
  tt <- as.matrix(rbind(x$tt)) > 0
  m <- as.vector(x$spec[, 2])
  keep <- m > 0
  tt <- tt[keep, , drop = FALSE]
  m <- m[keep]
  if (abs(sum(m) - 1) > 0.000001) {
    stop("Invalid data: the masses of a DSM must add to one.")
  }
  size <- ncol(tt)
  pl <- as.vector(m %*% tt)   # contour function
  rfocal <- function(n, theta = NULL) {
    if (is.null(theta)) {
      idx <- sample.int(length(m), n, replace = TRUE, prob = m)
    } else {
      idx <- integer(n)
      for (th in unique(theta)) {
        who <- which(theta == th)
        rows <- which(tt[, th])
        idx[who] <- rows[sample.int(length(rows), length(who), replace = TRUE, prob = m[rows])]
      }
    }
    return(tt[idx, , drop = FALSE])
  }
  cnames <- colnames(tt)
  if (is.null(cnames)) {
    cnames <- paste("col", 1:size, sep = "")
  }
  y <- list(size = size, logpl = log(pl), rfocal = rfocal, member = function(theta, A) { as.logical(A[theta]) }, cnames = cnames, infovar = x$infovar, varnames = x$varnames, valuenames = x$valuenames, inforel = x$inforel)
  class(y) <- "DSMfun"
  return(y)
}
#
# Internal: check a list of DSMs and convert them to the functional form
asDSMfunList <- function(x) {
  if (inherits(x, c("DSMspec", "bcaspec", "DSMfun"))) {
    x <- list(x)
  }
  if (!is.list(x) || length(x) < 1) {
    stop("Input must be a list of DSMs.")
  }
  x <- lapply(x, asDSMfun)
  size <- x[[1]]$size
  for (k in seq_along(x)) {
    if (x[[k]]$size != size) {
      stop("Nb of elements of the SSRs of the DSMs not equal.")
    }
    if (any(x[[k]]$cnames != x[[1]]$cnames)) {
      stop("Value names of the SSRs differ. Check value names of variables as well as their position.")
    }
  }
  return(x)
}
#
# Internal: log(sum(exp(x)))
logSumExp <- function(x) {
  M <- max(x)
  if (!is.finite(M)) {
    return(M)
  }
  return(M + log(sum(exp(x - M))))
}
