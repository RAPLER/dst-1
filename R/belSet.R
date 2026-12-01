#' Sets of elements chosen from the belief function of a DSM
#'
#' Two decision functions which return a subset \eqn{S} of the frame, given a normalized DSM.
#' @details \itemize{
#'  \item \code{belSet} returns the set which minimises the loss \deqn{L(S) = k |S| + 1 - Bel(S),}{L(S) = k |S| + 1 - Bel(S),} where \eqn{k} is the cost of adding one element to the set and \eqn{1 - Bel(S)} is the belief missed by the set. A focal set contributes its mass only if all its elements are selected. This is a maximum closure problem, written as a linear program. Its constraint matrix is totally unimodular, so the solution of the linear program is a set: no integer constraint is needed.
#'  \item \code{minBelSet} returns the smallest set \eqn{S} such that \eqn{Bel(S) \ge} \code{level}. This is an integer linear program.
#'  }
#'  Both functions need the package \code{lpSolve}.
#' @aliases minBelSet
#' @param x A normalized DSM, an object of class \code{DSMspec}. It can be the result of an exact combination (see \code{\link{DSC}}, \code{\link{normalize}}) or of a sampled one (see \code{\link{dsrSample}}).
#' @param k The cost of one element of the set, a positive number. A smaller cost gives a larger set.
#' @return A list: \itemize{
#'  \item \code{set} The names of the elements of the set.
#'  \item \code{tt} The set as a one-row (0,1) matrix, in the same format as \code{x$tt}.
#'  \item \code{bel} The degree of belief of the set.
#'  \item \code{plau} The degree of plausibility of the set.
#'  \item \code{size} The number of elements of the set.
#'  \item \code{loss} For \code{belSet}, the value of the loss.
#'  }
#' @author Peiyuan Zhu
#' @export
#' @examples
#' # Fine-mapping example: Y_1 = 1, X_1 = (1,1,0); Y_2 = 0, X_2 = (1,0,0)
#' ss_Z <- SSR(varnames = "Z", idvar = 1, size = 3, cnames = c("X1", "X2", "X3"))
#' t1 <- DSM(tt = matrix(c(1,1,0,1,1,1), ncol = 3, byrow = TRUE), m = c(0.5, 0.5), ssr = ss_Z)
#' t2 <- DSM(tt = matrix(c(0,1,1,1,1,1), ncol = 3, byrow = TRUE), m = c(0.5, 0.5), ssr = ss_Z)
#' z <- normalize(DSC(t1, t2))
#' if (requireNamespace("lpSolve", quietly = TRUE)) {
#'   belSet(z, k = 0.2)
#'   minBelSet(z, level = 0.5)
#' }
belSet <- function(x, k) {
  if (!is.numeric(k) || length(k) != 1 || k <= 0) {
    stop("Parameter k must be a positive number.")
  }
  p <- belSetPrep(x)
  nS <- p$nS
  nF <- p$nF
  # variables: s (one per element of the frame), z (one per focal set)
  # maximise sum(m * z) - k * sum(s) subject to z_A <= s_theta for theta in A
  obj <- c(rep(-k, nS), p$m)
  nclos <- max(p$closure[, 1])
  cons <- rbind(p$closure, cbind(nclos + 1:nS, 1:nS, 1))   # s <= 1
  dir <- rep("<=", nclos + nS)
  rhs <- c(rep(0, nclos), rep(1, nS))
  sol <- lpSolve::lp(direction = "max", objective.in = obj, const.dir = dir, const.rhs = rhs, dense.const = cons)
  if (sol$status != 0) {
    stop("The linear program could not be solved.")
  }
  s <- round(sol$solution[1:nS]) > 0
  r <- belSetResult(p, s)
  r$loss <- k * r$size + 1 - r$bel
  return(r)
}
#' @rdname belSet
#' @param level The degree of belief to reach, a number of the interval \code{[0,1]}.
#' @export
minBelSet <- function(x, level) {
  if (!is.numeric(level) || length(level) != 1 || level < 0 || level > 1) {
    stop("Parameter level must be a number of the interval [0,1].")
  }
  p <- belSetPrep(x)
  nS <- p$nS
  nF <- p$nF
  # minimise sum(s) subject to sum(m * z) >= level and z_A <= s_theta for theta in A
  obj <- c(rep(1, nS), rep(0, nF))
  nclos <- max(p$closure[, 1])
  cons <- rbind(p$closure, cbind(nclos + 1, nS + 1:nF, p$m))
  dir <- c(rep("<=", nclos), ">=")
  # guard against the rounding of masses adding to one
  rhs <- c(rep(0, nclos), min(level, sum(p$m)) - 1e-9)
  sol <- lpSolve::lp(direction = "min", objective.in = obj, const.dir = dir, const.rhs = rhs, dense.const = cons, all.bin = TRUE)
  if (sol$status != 0) {
    stop("The integer linear program could not be solved.")
  }
  s <- round(sol$solution[1:nS]) > 0
  return(belSetResult(p, s))
}
#
# Internal: checks and closure constraints common to belSet and minBelSet
belSetPrep <- function(x) {
  if (!requireNamespace("lpSolve", quietly = TRUE)) {
    stop("Package lpSolve is needed for this function. Please install it.")
  }
  if (!inherits(x, c("DSMspec", "bcaspec"))) {
    stop("Input argument not of class DSMspec.")
  }
  if (is.null(x$tt)) {
    if (is.null(x$ssnames)) {
      stop("No description matrix and no subsets names found.")
    }
    x$tt <- ttmatrix(x$ssnames)
  }
  tt <- as.matrix(rbind(x$tt)) > 0
  m <- as.vector(x$spec[, 2])
  if (any(m[rowSums(tt) == 0] > 0.000001)) {
    stop("Invalid data: Empty set among the focal sets. Normalization necessary. Apply function normalize to your DSM.")
  }
  keep <- (m > 0) & (rowSums(tt) > 0)
  tt <- tt[keep, , drop = FALSE]
  m <- m[keep]
  nS <- ncol(tt)
  nF <- nrow(tt)
  # one constraint z_A - s_theta <= 0 for each pair (A, theta), theta in A
  pairs <- which(tt, arr.ind = TRUE)
  np <- nrow(pairs)
  closure <- rbind(cbind(1:np, pairs[, 2], -1), cbind(1:np, nS + pairs[, 1], 1))
  cnames <- colnames(x$tt)
  if (is.null(cnames)) {
    cnames <- paste("col", 1:nS, sep = "")
  }
  return(list(tt = tt, m = m, nS = nS, nF = nF, closure = closure, cnames = cnames))
}
#
# Internal: describe the set s (logical vector)
belSetResult <- function(p, s) {
  inside <- as.vector(p$tt %*% (!s)) == 0   # focal sets included in s
  meets <- as.vector(p$tt %*% s) > 0        # focal sets which intersect s
  tt <- matrix(s * 1, nrow = 1, dimnames = list(NULL, p$cnames))
  return(list(set = p$cnames[s], tt = tt, bel = sum(p$m[inside]), plau = sum(p$m[meets]), size = sum(s)))
}
