#' Generate package reference manual.
#'
#' @param pkg Package description, can be path or package name.  See
#'     \code{\link[devtools]{as.package}} for more information.
#' @param path Path in which to produce the manual.  If \code{NULL}, defaults to
#'     the root directory of the package.
#' @param preview Preview generated PDF file.
#' @param overwrite Overwrite output file if it exists.
#' @returns The output of the system command used to generate the manual.
#' @note Requires package \pkg{devtools}.
#' @export
#' @examples
#' ## Generate reference manual for the 'basr' package in the temp dir:
#' require("devtools")
#' manual(find.package("basr"), path = tempdir())
#' ## Clean file in temp dir:
#' unlink(paste(tempdir(), "basr.pdf", sep = "/"))
#' @author Mathieu Basille \email{mathieu@@basille.org}
manual <- function(pkg = ".", path = NULL, preview = TRUE, overwrite = FALSE) {
    if (!requireNamespace("devtools", quietly = TRUE)) {
        stop(
            "Package \"devtools\" must be installed to use this function.",
            call. = FALSE
        )
    }
    pkg <- devtools::as.package(pkg)
    if (is.null(path))
        path <- paste(dirname(pkg$path), noquote(pkg$package),
            sep = "/")
    prev <- ifelse(preview, "", " --no-preview")
    over <- ifelse(overwrite, " --force", "")
    cmd <- paste("R CMD Rd2pdf ", shQuote(pkg$path), " -o ",
        path, "/", noquote(pkg$package), ".pdf", prev, over,
        sep = "")
    system(cmd)
}
