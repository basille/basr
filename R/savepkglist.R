#' Display, save or load the list of attached packages.
#'
#' \code{attpkglist} simply lists all attached packages (i.e. not base
#' packages).
#'
#' \code{savepkglist} saves the list of all attached packages in a file, with
#' one package per line.
#'
#' \code{loadpkglist} loads a list of packages from a file. The file should
#' contain one package name per line, without quotes, and no empty line. If the
#' packages are not installed, the function sends a warning.
#'
#' \code{.loadpkglist} automatically loads the \code{.Rpackages} file at startup
#' (see the Note below).
#'
#' @param file The name of the file in which to save the list of attached
#'     packages, or from which to load it. The path is relative to the current
#'     working directory.
#' @returns \code{attpkglist} returns a character vector with the list of
#'     attached packages (that are not from base R) or \code{NULL} if
#'     none. Other functions are called for side effects and do not return a
#'     value.
#' @note To automatically load a \code{.Rpackages} list (for instance saved by
#'     \code{\link{save.image}} or \code{\link{q}}) at startup, add this in
#'     your \code{.Rprofile}:
#'
#' \preformatted{### Load packages at the start of R if the package list exists
#' basr:::.loadpkglist()}
#'
#' Essentially, the function appends the list of packages at the end of the
#' \code{defaultPackages} option (see \code{\link[base]{options}} for this
#' option; see also \code{\link[base]{Startup}} for more details about the
#' initialization at start of an R session).
#' @author Mathieu Basille \email{mathieu@@basille.org}
#' @export
#' @examples
#' ## Show the list of attached packages:
#' attpkglist()
#'
#' ## Save the list of packages in file 'list.Rpackages' in the session
#' ## temporary folder:
#' savepkglist(file = paste0(tempdir(), "/list.Rpackages"))
#'
#' ## What's in 'list.Rpackages'?
#' readLines(con = paste0(tempdir(), "/list.Rpackages"))
#'
#' ## Clean up:
#' unlink(paste0(tempdir(), "/list.Rpackages"))
savepkglist <- function(file) {
    packages <- attpkglist()
    if (missing(file)) {
        stop("'file' must be specified.")
    }
    if (is.null(packages)) {
        message("No attached package to save.")
    } else {
        cat(paste0(paste(packages, collapse = "\n"), "\n"),
            file = file, sep = "")
    }
}

#' @rdname savepkglist
#' @export
#' @importFrom utils packageDescription
attpkglist <- function() {
    package <- grep("^package:", search(), value = TRUE)
    keep <- sapply(package, function(x) x == "package:base" ||
        !is.null(attr(as.environment(x), "path")))
    package <- sub("^package:", "", package[keep])
    pkgDesc <- lapply(package, packageDescription)
    basePkgs <- sapply(pkgDesc, function(x) !is.null(x$Priority) &&
        x$Priority == "base")
    if (any(!basePkgs))
        return(package[!basePkgs])
    else return(NULL)
}

#' @rdname savepkglist
#' @export
loadpkglist <- function(file) {
    if (missing(file))
        stop("'file' must be provided.")
    lapply(readLines(file), require, character.only = TRUE)
    return(invisible())
}

.loadpkglist <- function() {
    if (file.exists(".Rpackages")) {
        options(defaultPackages = unique(c(getOption("defaultPackages"),
            rev(readLines(".Rpackages")))))
    }
}
