#' Newton Raphson Method
#'
#' Finds a root of a function using the Newton-Raphson method.
#'
#' @param f Function whose root will be searched.
#' @param f_prime Derivative of f.
#' @param x0 Initial value.
#' @param tol Tolerance.
#' @param max_iter Maximum iterations.
#'
#' @return Root approximation.
#'
#' @export





newton_raphson <- function(f, f_prime, x0, tol = 1e-6, max_iter = 100) {
  x <- x0
  for (i in 1:max_iter) {
    fx <- f(x)
    dfx <- f_prime(x)
    if (abs(dfx) < tol) {
      stop("Derivative is too small, method fails.")
    }
    x_new <- x - fx / dfx
    if (abs(x_new - x) < tol) {
      return(x_new)
    }
    x <- x_new
  }
  stop("Maximum iterations reached without convergence.")
}
