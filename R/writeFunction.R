#' Prints a function to a file
#'
#' Prints a function to a file.
#'
#' @param fun A function.
#' @param file A character string naming a file. By default, write the function
#'     in \code{<fun>.R} in the working directory.
#' @returns No return value, function called for side effects.
#' @author Mathieu Basille <\email{mathieu@@basille.org}>
#' @export
#' @examples
#' \dontrun{
#' f1 <- function(x) {
#'     ## Comment
#'     print(x)
#' }
#' writeFunction(f1)
#' rm(f1)
#' source("f1.R")
#' file.remove("f1.R")
#' f1(3)}
writeFunction <- function(fun, file = NULL) {
    if (!is.function(fun))
        stop("fun should be a function")
    name <- deparse(substitute(fun))
    if (is.null(file))
        connection <- file(paste0(name, ".R"))
    else connection <- file(file)
    writeChar(paste0(name, " <- "), paste0(name, ".R"), eos = NULL)
    dput(fun, connection)
    close(connection)
}
