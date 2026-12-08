#' Cut into classes of equal size
#'
#' Cut a numeric vector into k classes of (roughly) equal size, by increasing
#' order.
#'
#' @param x Numeric vector to cut.
#' @param k The number of classes.
#' @param labels Labels for the levels of the resulting category. If \code{NULL}
#'     (default), labels are build using \code{"(a,b]"} interval notation; if
#'     \code{FALSE}, labels are constructed using simple integer
#'     codes. Alternatively, a custom vector of length \code{k} can be used.
#' @returns A vector with the same lenght as \code{x} giving the \code{k}
#'     classes for each element of \code{x}.
#' @author Mathieu Basille \email{mathieu@@basille.org} and Emiel van Loon
#' @export
#' @importFrom stats quantile
#' @examples
#' ## Some random data:
#' bla <- rnorm(100)
#' summary(bla)
#'
#' ## Cut in 10 groups:
#' (bli <- kcut(bla))
#' table(bli)
#'
#' ## Arguments 'labels':
#' table(kcut(bla, labels = FALSE))
#' table(kcut(bla, labels = LETTERS[1:10]))
kcut <- function(x, k = 10, labels = NULL) {
    ## Check that x is numeric
    if (!is.numeric(x))
        stop("'x' must be numeric.")
    ## Check that k is a single positive integer > 1
    if (!(length(k) == 1 & k >= 1 & isTRUE(all.equal(k, as.integer(k)))))
        stop("'k' must be a single integer greater than 1.")
    ## Cut according to k quantiles
    cut(x, quantile(x, probs = seq(0, 1, length.out = k + 1)),
        include.lowest = TRUE, labels = labels)
}
