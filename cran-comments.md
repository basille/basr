# Submission

* This is a **resubmission** for a new package. See below responses to comments
  as well as test environments, `R CMD check` results and downstream
  dependencies.
  
## Responses to comments

Many thanks for this extensive review. I was not aware of the documentation
provided through the CRAN cookbook, and this proved very useful. I have tried
to account for all comments, as described here.

> The Description field is intended to be a (one paragraph) description of what
> the package does and why it may be useful. Please add more details about the
> package functionality and implemented methods in your Description text.

The Description is now extensive with respects to the package content. 

> Please add \value to .Rd files regarding exported methods and explain the
> functions results in the documentation. Please write about the structure of
> the output (class) and also what the output means. (If a function does not
> return a value, please document that too, e.g. \value{No return value, called
> for side effects} or similar)

Done.

> \dontrun{} should only be used if the example really cannot be executed
> (e.g. because of missing additional software, missing API keys, ...) by the
> user. That's why wrapping examples in \dontrun{} adds the comment ("# Not
> run:") as a warning for the user. Does not seem necessary. Please replace
> \dontrun with \donttest.

Done: calls to \dontrun{} have been replaced by \donttest or if(interactive()){}
when calling interactive plots.

> You write information messages to the console that cannot be easily
> suppressed. It is more R like to generate objects that can be used to extract
> the information a user is interested in, and then print() that object. Instead
> of print()/cat() rather use message()/warning() or if(verbose)cat(..) (or
> maybe stop()) if you really have to write text to the console. (except for
> print, summary, interactive functions)

Done. Exceptions are: 
- `savepkglist()` uses `cat(..., file = file)` to print to a file.
- `session_info_md()` to print to the console on purpose (to pick the output in
  RMarkdown files)
- `print.*` functions.

> Please ensure that your functions do not write by default or in your
> examples/vignettes/tests in the user's home filespace (including the package
> directory and getwd()). This is not allowed by CRAN policies. Please omit any
> default path in writing functions. In your examples/vignettes/tests you can
> write to tempdir().

For more details: <https://contributor.r-project.org/cran-cookbook/code_issues.html#writing-files-and-directories-to-the-home-filespace>

Done.
(except for writeFunction default + savepkglist default)

> Please make sure that you do not change the user's options, par or working
> directory. If you really have to do so within functions, please ensure with an
> *immediate* call of on.exit() that the settings are reset when the function is
> exited. 

Done. 

> Please always make sure to reset to user's options(), working directory or
> par() after you changed it in examples and vignettes and demos.

Done. 

> Please do not install packages in your functions, examples or vignette. This
> can make the functions,examples and cran-check very slow.

Done. The function `install_selected()` has been replaced by
`selected_packages()`, which simply returns a list of packages, that can be
manually installed by the user with `pak::pkg_install()`.

> You are using installed.packages() in your code. As mentioned in the notes of
> installed.packages() help page, this can be very slow. Therefore do not use
> installed.packages().

Done: The function `selected_packages()` (which replaces `install_selected()`)
now uses `find.package()` instead; the function `update_all_packages()` has been
removed from the package.

## Test environments

* Local: Debian GNU/Linux 13 (trixie), R version 4.5.3 (2026-03-11)
* winbuilder: x86_64-w64-mingw32, R version 4.6.2 (2026-10-29 ucrt)
* winbuilder: x86_64-w64-mingw32, R Under development (unstable) (2026-11-07
  r90850 ucrt)

## R CMD check results

* Local, with devtools::check(remote = TRUE, manual = TRUE):

0 errors | 0 warnings | 1 note

The note is about StackOverflow URLs, which are valid but return a 403 error:

  Found the following (possibly) invalid URLs:
    URL: https://stackoverflow.com/a/9839949
      From: man/memUse.Rd
      Status: 403
      Message: Forbidden
    URL: https://stackoverflow.com/questions/1358003/tricks-to-manage-the-available-memory-in-an-r-session
      From: man/memUse.Rd
      Status: 403
      Message: Forbidden

* winbuilder:

The note is about CRAN incoming feasibility:

  Maintainer: 'Mathieu Basille <mathieu@basille.org>'

  New submission

## Downstream dependencies

There are currently no downstream dependencies for this package.
