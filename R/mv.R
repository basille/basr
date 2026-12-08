#' Rename an R object
#'
#' Rename an R object.
#'
#' @param from The name of an R object, with or without quotes.
#' @param to The new name, with or without quotes.
#' @returns No return value, function called for side effects.
#' @author Jean Lobry
#' @export
#' @examples
#' ## Create a dummy object in the workspace:
#' bla <- 2
#' ls()
#'
#' ## Rename and check it:
#' mv(bla, bli)
#' bli
#' ls()
mv <- function(from, to) {
    noms <- as.list(match.call())
    if (noms$from != noms$to) {
        eval.parent(parse(text = paste(noms$from, "->", noms$to)))
        eval.parent(parse(text = paste("rm(", noms$from, ")")))
    }
}
