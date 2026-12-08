#' Coefficient of variation
#'
#' Computes the coefficient of variation (i.e. \code{sd / mean}) of the values
#' in \code{x}.  If \code{conf.int = TRUE}, confidence intervals are also
#' computed.
#'
#' @param x A numeric vector
#' @param na.rm Logical.  Should missing values be removed?
#' @param conf.int Logical. Should confidence intervals be computed?
#' @param conf.level Confidence level of the interval.
#' @param method The method to compute the confidence intervale. Either the
#'     naive (\code{naive}), the McKay (\code{mckay}) or the modified McKay
#'     (\code{mckaymod}, default) approximation.
#' @returns If \code{conf.int = FALSE}, returns a single value with the
#'     coefficient of variation. If \code{conf.int = TRUE}, returns a list with
#'     the coefficient of variation in the first element, the confidence
#'     interval in the second and the method in the third.
#' @author From Kevin Wright, modified by Mathieu Basille
#'     \email{mathieu@@basille.org}
#' @section Original URL (not available anymore):
#'     \code{http://tolstoy.newcastle.edu.au/R/e2/help/07/06/19043.html}
#' @references Vangel, M. G. (1996) Confidence intervals for a normal
#'     coefficient of variation. The American Statistician, 50: 21-26
#' @export
#' @importFrom stats na.omit qchisq var
#' @examples
#' xx <- 1:10
#' cv(xx)
#' sd(xx)/mean(xx)
#' cv(xx, conf.int = TRUE)
cv <- function(x, na.rm = FALSE, conf.int = FALSE, conf.level = 0.95, method =
          c("mckaymod", "mckay", "naive")) {
    if (na.rm)
        x <- na.omit(x)
    if (any(x < 0))
        warning("Coefficient of variation should only be computed on non-negative values.")
    v <- length(x) - 1
    mu <- mean(x)
    sigma <- sqrt(var(x))
    cv <- sigma / mu
    if (conf.int) {
        alpha <- 1 - conf.level
        method <- match.arg(method)
        t1 <- qchisq(1 - alpha / 2, v) / v
        t2 <- qchisq(alpha / 2, v) / v
        if (method == "naive") {
            lower <- cv / sqrt(t1)
            upper <- cv / sqrt(t2)
            method <- "naive method"
        }
        if (method == "mckay") {
            u1 <- v * t1
            u2 <- v * t2
            lower <- cv / sqrt((u1 / (v + 1) - 1) * cv^2 + u1 / v)
            upper <- cv / sqrt((u2 / (v + 1) - 1) * cv^2 + u2 / v)
            method <- "McKay approximation"
        }
        if (method == "mckaymod") {
            u1 <- v * t1
            u2 <- v * t2
            lower <- cv / sqrt(((u1 + 2) / (v + 1) - 1) * cv^2 + u1 / v)
            upper <- cv / sqrt(((u2 + 2) / (v + 1) - 1) * cv^2 + u2 / v)
            method <- "modified McKay approximation"
        }
        conf.int <- c(lower, upper)
        attr(conf.int, "conf.level") <- conf.level
        if (cv > 0.33) {
            warn <- warning("Confidence interval may be approximate.")
            attr(conf.int, "warn") <- warn
        }
        names(cv) <- "cv"
        cv <- list(statistic = cv, conf.int = conf.int, method = method)
        class(cv) <- "cvtest"
    } else {
        names(cv) <- "cv"
    }
    return(cv)
}

#' @param x An object of class \code{cvtest}.
#' @param digits Number of significant digits to be used.
#' @param prefix String, passed to \code{strwrap} for displaying the
#'     \code{method} component of the \code{cvtest} object.
#' @param ... Further arguments passed to or from other methods.
#' @return The argument \code{x}, invisibly, as for all \code{print} methods.
#' @rdname cv
#' @export
print.cvtest <- function(x, digits = getOption("digits"), prefix = "\t", ...) {
    cat("\n")
    cat(strwrap(paste("Coefficient of variation computed with", x$method), prefix = prefix), sep = "\n")
    cat("\n")
    cat(paste0("CV = ", format(x$statistic, digits = max(1L, digits - 2L)), "\n"))
    cat(format(100 * attr(x$conf.int, "conf.level")), " percent confidence interval:\n",
        " ", paste(format(x$conf.int[1:2], digits = digits),
            collapse = " "), "\n", sep = "")
    if (!is.null(attr(x$conf.int, "warn")))
        cat(paste0(attr(x$conf.int, "warn"), "\n"))
    cat("\n")
    invisible(x)
}
