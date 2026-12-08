#' Prints a function to a file
#'
#' Prints the code of a function to a text file.
#'
#' @param fun A function.
#' @param file A character string naming a file. By default, write the function
#'     in \code{<fun>.R} in the working directory.
#' @returns No return value, function called for side effects.
#' @author Mathieu Basille \email{mathieu@@basille.org}
#' @export
#' @examples
#' f1 <- function(x) {
#'     ## Simple function that returns x+1
#'     x + 1
#' }
#'
#' ## Write function f1 in the session temporary directory:
#' writeFunction(f1, file = paste0(tempdir(), "/f1.R"))
#'
#' ## Remove f1 from the workspace, and bringing it back from the saved file:
#' rm(f1)
#' source(paste0(tempdir(), "/f1.R"))
#' f1(3)
#'
#' ## Clean up:
#' unlink(paste0(tempdir(), "/f1.R"))
writeFunction <- function(fun, file) {
    if (!is.function(fun))
        stop("fun should be a function")
    name <- deparse(substitute(fun))
    if (missing(file))
        connection <- file(paste0(name, ".R"))
    else connection <- file(file)
    writeChar(paste0(name, " <- ", paste(deparse(fun, control = "useSource"),
        collapse = "\n"), "\n"), con = connection, eos = NULL)

    ##     paste0(name, " <- "), con = connection, eos = NULL)
    ## dput(fun, file = connection, control = "useSource")
    close(connection)
}
