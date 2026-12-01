#' Dempster-Shafer model on continuous parameters, with boxes as focal sets
#'
#' The other DSMs of the package are defined on a finite frame. Function \code{boxDSM} defines a DSM on \eqn{d} continuous parameters \eqn{\theta = (\theta_1, \ldots, \theta_d)}, each one living in the interval \code{[0,1]}. A focal set is a box, the product of one interval per parameter. The mass is spread over infinitely many focal sets, so the DSM is not a table of masses: it is represented by a weighted sample of its random focal set.
#' @details A box is always a convex set, which is what keeps the calculus simple: the intersection of two boxes is a box, and it is empty as soon as one of its intervals is empty. A model where a missing value turns a constraint into an "or" gives unions of boxes, which are not covered. Coding "not measured" as a value of its own (an additional situation with its own parameter) keeps the focal sets convex.
#'
#' The end points of the intervals are treated as included. This makes no difference for the continuous distributions used here.
#' @param lower A matrix of \code{n} rows and \code{d} columns: the lower end points of the intervals, one row per draw of the focal set. A vector is taken as a one-column matrix.
#' @param upper A matrix of the same size: the upper end points.
#' @param logw Optional. The log weights of the draws. Equal weights if omitted.
#' @param varnames The names of the parameters. Taken from the column names of \code{lower} if present, generated otherwise.
#' @param log1mcon The log of \eqn{1 - \kappa}, where \eqn{\kappa} is the conflict already removed from the DSM. 0 (no conflict) by default.
#' @return An object of class \code{DSMbox}: \itemize{
#'  \item \code{lower}, \code{upper} The end points of the intervals.
#'  \item \code{logw} The log weights of the draws.
#'  \item \code{varnames} The names of the parameters.
#'  \item \code{log1mcon} The log of \eqn{1 - \kappa}.
#'  \item \code{con} The conflict \eqn{\kappa}.
#'  \item \code{ess} The effective sample size.
#'  }
#' @author Peiyuan Zhu
#' @export
#' @seealso \code{\link{binomDSM}}, \code{\link{DSCbox}}, \code{\link{DSAbox}}
#' @examples
#' # The vacuous DSM on one parameter
#' boxDSM(lower = 0, upper = 1, varnames = "theta")
boxDSM <- function(lower, upper, logw = NULL, varnames = NULL, log1mcon = 0) {
  if (!is.matrix(lower)) { lower <- matrix(lower, ncol = 1) }
  if (!is.matrix(upper)) { upper <- matrix(upper, ncol = 1) }
  if (any(dim(lower) != dim(upper))) {
    stop("Parameters lower and upper must have the same dimensions.")
  }
  if (any(lower > upper)) {
    stop("Invalid data: empty box among the focal sets.")
  }
  if (any(lower < 0) || any(upper > 1)) {
    stop("The intervals must be included in [0,1].")
  }
  n <- nrow(lower)
  if (is.null(logw)) {
    logw <- rep(0, n)
  }
  if (length(logw) != n) {
    stop("Length of logw not equal to the number of draws.")
  }
  if (is.null(varnames)) {
    varnames <- colnames(lower)
  }
  if (is.null(varnames)) {
    varnames <- paste("theta", 1:ncol(lower), sep = "")
  }
  if (length(varnames) != ncol(lower) || anyDuplicated(varnames) > 0) {
    stop("Parameter varnames must be a vector of distinct names, one for each parameter.")
  }
  colnames(lower) <- varnames
  colnames(upper) <- varnames
  w <- exp(logw - max(logw))
  y <- list(lower = lower, upper = upper, logw = logw, varnames = varnames, log1mcon = log1mcon, con = -expm1(log1mcon), ess = sum(w)^2 / sum(w^2))
  class(y) <- "DSMbox"
  return(y)
}
#' Dempster's DSM for the probability of a binary event, from counts
#'
#' Each recorded binary value comes with its own auxiliary variable \eqn{U}, uniform on \code{[0,1]}, through the relation "\eqn{x = 1} if \eqn{U < \theta}". Observing \eqn{x = 1} gives the focal set \eqn{\{\theta > U\}}, and observing \eqn{x = 0} gives \eqn{\{\theta \le U\}}. The combination by Dempster's rule of the DSMs of \eqn{n_1} values equal to 1 and \eqn{n_0} values equal to 0 is known in closed form: its random focal set is the interval \eqn{[L, L + W]} where \eqn{(L, W, 1 - L - W)} follows the Dirichlet distribution of parameters \eqn{(n_1, 1, n_0)}. Function \code{binomDSM} draws this interval directly, for one or several parameters.
#' @details With several parameters (e.g. one for each situation of a staged event tree), the values recorded in the same situation are pooled into the counts of that situation, the intervals of the parameters are independent and the focal set is a box.
#'
#' The conflict removed by the combination of the \eqn{n_1 + n_0} values of one parameter is also known in closed form: \eqn{1 - \kappa} is the inverse of the binomial coefficient \eqn{{n_1 + n_0} \choose {n_1}}. It is stored on the log scale, since it can be extremely small.
#' @param n1 A vector of the counts of values equal to 1, one count for each parameter.
#' @param n0 A vector of the counts of values equal to 0, one count for each parameter.
#' @param n The number of draws of the focal set.
#' @param varnames The names of the parameters. Taken from the names of \code{n1} if present, generated otherwise.
#' @return An object of class \code{DSMbox}. See \code{\link{boxDSM}}.
#' @author Peiyuan Zhu
#' @export
#' @seealso \code{\link{boxDSM}}, \code{\link{DSCbox}}, \code{\link{DSAbox}}
#' @references \itemize{
#'   \item Dempster, A. P., (1966). New methods for reasoning towards posterior distributions based on sample data. The Annals of Mathematical Statistics, 37(2), 355-374.
#'   \item Dempster, A., (2008). The Dempster–Shafer calculus for statisticians. International Journal of approximate reasoning, 48(2), 365-377.
#' }
#' @examples
#' # Two situations: 7 successes out of 10 in the first, 2 out of 12 in the second
#' set.seed(1)
#' x <- binomDSM(n1 = c(theta0 = 7, theta1 = 2), n0 = c(3, 10), n = 2000)
#' # Assertion: theta0 > 0.5
#' DSAbox(x, lower = c(theta0 = 0.5))
#' # Assertion: theta0 > theta1
#' DSAbox(x, g = function(th) th[, "theta0"] - th[, "theta1"], range = c(0, 1))
binomDSM <- function(n1, n0, n = 1000, varnames = NULL) {
  if (length(n1) != length(n0)) {
    stop("Parameters n1 and n0 must have the same length.")
  }
  if (any(n1 < 0) || any(n0 < 0)) {
    stop("Counts must be non-negative.")
  }
  if (is.null(varnames)) {
    varnames <- names(n1)
  }
  d <- length(n1)
  n1 <- as.vector(n1)
  n0 <- as.vector(n0)
  # Dirichlet(n1, 1, n0) from gamma variables; a zero count gives a zero part
  g1 <- matrix(stats::rgamma(n * d, shape = rep(n1, each = n)), nrow = n)
  g2 <- matrix(stats::rexp(n * d), nrow = n)
  g3 <- matrix(stats::rgamma(n * d, shape = rep(n0, each = n)), nrow = n)
  tot <- g1 + g2 + g3
  lower <- g1 / tot
  upper <- pmin((g1 + g2) / tot, 1)
  upper[g3 == 0] <- 1
  log1mcon <- -sum(lchoose(n1 + n0, n1))
  return(boxDSM(lower = lower, upper = upper, varnames = varnames, log1mcon = log1mcon))
}
#' Up-projection and down-projection of a DSM with boxes as focal sets
#'
#' Function \code{uprojBox} extends a DSM of class \code{DSMbox} to a larger set of parameters: the focal sets are extended with the whole interval \code{[0,1]} on each new parameter. Function \code{dprojBox} reduces the DSM to a subset of its parameters: the intervals of the other parameters are dropped.
#' @aliases dprojBox
#' @param x A DSM of class \code{DSMbox}. See \code{\link{boxDSM}}.
#' @param varnames For \code{uprojBox}, the names of the parameters of the larger space, which must include the parameters of \code{x}. For \code{dprojBox}, the names of the parameters to keep.
#' @return An object of class \code{DSMbox}.
#' @author Peiyuan Zhu
#' @export
#' @examples
#' set.seed(1)
#' x <- binomDSM(n1 = c(theta0 = 7), n0 = 3, n = 5)
#' y <- uprojBox(x, varnames = c("theta0", "theta1"))
#' y$upper
#' dprojBox(y, varnames = "theta0")$upper
uprojBox <- function(x, varnames) {
  if (!inherits(x, "DSMbox")) {
    stop("Input argument not of class DSMbox.")
  }
  if (!all(x$varnames %in% varnames)) {
    stop("Parameter varnames must include the names of the parameters of x.")
  }
  n <- nrow(x$lower)
  lower <- matrix(0, nrow = n, ncol = length(varnames), dimnames = list(NULL, varnames))
  upper <- matrix(1, nrow = n, ncol = length(varnames), dimnames = list(NULL, varnames))
  lower[, x$varnames] <- x$lower
  upper[, x$varnames] <- x$upper
  return(boxDSM(lower = lower, upper = upper, logw = x$logw, varnames = varnames, log1mcon = x$log1mcon))
}
#' @rdname uprojBox
#' @export
dprojBox <- function(x, varnames) {
  if (!inherits(x, "DSMbox")) {
    stop("Input argument not of class DSMbox.")
  }
  if (!all(varnames %in% x$varnames)) {
    stop("Invalid parameter name.")
  }
  return(boxDSM(lower = x$lower[, varnames, drop = FALSE], upper = x$upper[, varnames, drop = FALSE], logw = x$logw, varnames = varnames, log1mcon = x$log1mcon))
}
#' Sample-based combination of two DSMs with boxes as focal sets
#'
#' Dempster's rule is applied to two independent DSMs of class \code{DSMbox}: the draws of their random focal sets are paired, each pair of boxes is intersected, and the pairs with an empty intersection are discarded as conflict. The result is normalized. If the two DSMs are not defined on the same parameters, both are first extended to the union of their parameters (see \code{\link{uprojBox}}).
#' @details The draws are paired in the order they are stored, and the weights are multiplied. The number of pairs is the smaller of the two numbers of draws. The fraction of weight kept is an estimate of \eqn{1 - \kappa} for this combination; it is accumulated on the log scale with the conflict already recorded in \code{x} and \code{y}.
#'
#' This is plain sampling: the fraction of draws kept is the no-conflict probability, so the method fails when the conflict is close to 1. The effective sample size of the result (\code{ess}) shows when this happens. For values recorded on the same parameter, pool the counts in \code{\link{binomDSM}} instead of combining DSMs: the result is exact at any level of conflict.
#' @param x A DSM of class \code{DSMbox}. See \code{\link{boxDSM}}.
#' @param y A DSM of class \code{DSMbox}.
#' @return An object of class \code{DSMbox}, the normalized combination.
#' @author Peiyuan Zhu
#' @export
#' @examples
#' set.seed(1)
#' x <- binomDSM(n1 = c(theta = 3), n0 = 1, n = 5000)
#' y <- binomDSM(n1 = c(theta = 2), n0 = 2, n = 5000)
#' xy <- DSCbox(x, y)
#' xy$ess
#' # compare with the DSM of the pooled counts
#' DSAbox(xy, lower = 0.5)
#' DSAbox(binomDSM(n1 = c(theta = 5), n0 = 3, n = 5000), lower = 0.5)
DSCbox <- function(x, y) {
  if (!inherits(x, "DSMbox") || !inherits(y, "DSMbox")) {
    stop("One or more inputs not of class DSMbox.")
  }
  # 1. up-projection to the union of the parameters
  varnames <- union(x$varnames, y$varnames)
  x <- uprojBox(x, varnames)
  y <- uprojBox(y, varnames)
  # 2. pair the draws and intersect the boxes
  n <- min(nrow(x$lower), nrow(y$lower))
  i <- 1:n
  lower <- pmax(x$lower[i, , drop = FALSE], y$lower[i, , drop = FALSE])
  upper <- pmin(x$upper[i, , drop = FALSE], y$upper[i, , drop = FALSE])
  logw <- x$logw[i] + y$logw[i]
  ok <- rowSums(lower > upper) == 0
  if (!any(ok)) {
    stop("All the draws are in conflict. Increase the number of draws or pool the counts with binomDSM.")
  }
  # 3. conflict of this combination, on the log scale
  log1mcon_step <- logSumExp(logw[ok]) - logSumExp(logw)
  return(boxDSM(lower = lower[ok, , drop = FALSE], upper = upper[ok, , drop = FALSE], logw = logw[ok], varnames = varnames, log1mcon = x$log1mcon + y$log1mcon + log1mcon_step))
}
#' Dempster-Shafer analysis of an assertion on continuous parameters
#'
#' Degrees of unambiguous support \code{p}, unambiguous contradiction \code{q} and ambiguity \code{r} of an assertion written as a condition on the parameters of a DSM of class \code{DSMbox}. This is the counterpart of function \code{\link{DSA}} for continuous parameters.
#' @details Two kinds of assertions are available. \itemize{
#'  \item A box: "\eqn{a_j \le \theta_j \le b_j} for each parameter \eqn{j}", given by \code{lower} and \code{upper}. A focal set supports the assertion if it is included in the box, and contradicts it if the two boxes are disjoint.
#'  \item A condition on a quantity \eqn{g(\theta)}: "\eqn{g(\theta)} belongs to the interval \code{range}". The smallest and the largest value of \eqn{g} over each focal set are needed. They are taken over the vertices of the box, which is exact when \eqn{g} is monotone in each parameter separately (e.g. a difference, a product, a ratio or an odds ratio of parameters).
#'  }
#' @param x A DSM of class \code{DSMbox}. See \code{\link{boxDSM}}.
#' @param lower The lower bounds of the assertion, as a named vector. Parameters not named are not constrained. If there is only one parameter, the name can be omitted.
#' @param upper The upper bounds of the assertion, in the same format.
#' @param g Optional. A function of a matrix of parameter values (one row per point, columns named after the parameters), returning the vector of the values of the quantity of interest.
#' @param range With \code{g}: the assertion is that \eqn{g(\theta)} belongs to the interval \code{range}, a vector of length 2.
#' @return A named vector: \itemize{
#'  \item \code{p} the degree of unambiguous support (belief);
#'  \item \code{q} the degree of unambiguous contradiction (disbelief);
#'  \item \code{r} the degree of ambiguity;
#'  \item \code{plau} the degree of non-contradiction (plausibility);
#'  \item \code{rplau} the plausibility ratio;
#'  \item \code{ess} the effective sample size of the DSM.
#'  }
#' @author Peiyuan Zhu
#' @export
#' @examples
#' set.seed(1)
#' x <- binomDSM(n1 = c(theta0 = 7, theta1 = 2), n0 = c(3, 10), n = 2000)
#' DSAbox(x, lower = c(theta0 = 0.5))
#' DSAbox(x, g = function(th) th[, "theta0"] - th[, "theta1"], range = c(0, 1))
DSAbox <- function(x, lower = NULL, upper = NULL, g = NULL, range = NULL) {
  if (!inherits(x, "DSMbox")) {
    stop("Input argument not of class DSMbox.")
  }
  d <- length(x$varnames)
  n <- nrow(x$lower)
  w <- exp(x$logw - max(x$logw))
  w <- w / sum(w)
  if (is.null(g)) {
    #
    # 1. The assertion is a box
    #
    bound <- function(b, default) {
      z <- rep(default, d)
      names(z) <- x$varnames
      if (!is.null(b)) {
        if (is.null(names(b))) {
          if (length(b) != d) {
            stop("Bounds without names must have one value for each parameter.")
          }
          names(b) <- x$varnames
        }
        if (!all(names(b) %in% x$varnames)) {
          stop("Invalid parameter name.")
        }
        z[names(b)] <- b
      }
      return(z)
    }
    a <- bound(lower, 0)
    b <- bound(upper, 1)
    if (any(a > b)) {
      stop("Lower bound greater than upper bound.")
    }
    A <- matrix(a, nrow = n, ncol = d, byrow = TRUE)
    B <- matrix(b, nrow = n, ncol = d, byrow = TRUE)
    inside <- rowSums((x$lower < A) | (x$upper > B)) == 0    # span check
    outside <- rowSums((x$upper < A) | (x$lower > B)) > 0    # gap check
  } else {
    #
    # 2. The assertion is a condition on the quantity g
    #
    if (!is.function(g)) {
      stop("Parameter g must be a function.")
    }
    if (is.null(range) || length(range) != 2 || range[1] > range[2]) {
      stop("Parameter range must be a vector of two increasing numbers.")
    }
    if (d > 16) {
      stop("Too many parameters to enumerate the vertices of the boxes.")
    }
    gmin <- rep(Inf, n)
    gmax <- rep(-Inf, n)
    for (v in 0:(2^d - 1)) {
      pick <- bitwAnd(v, 2^(0:(d - 1))) > 0
      pt <- x$lower
      pt[, pick] <- x$upper[, pick]
      gv <- as.vector(g(pt))
      if (length(gv) != n) {
        stop("Function g must return one value for each row of its argument.")
      }
      gmin <- pmin(gmin, gv)
      gmax <- pmax(gmax, gv)
    }
    inside <- (gmin >= range[1]) & (gmax <= range[2])
    outside <- (gmax < range[1]) | (gmin > range[2])
  }
  p <- sum(w[inside])
  q <- sum(w[outside])
  plau <- 1 - q
  return(c(p = p, q = q, r = plau - p, plau = plau, rplau = plau / (1 - p), ess = x$ess))
}
