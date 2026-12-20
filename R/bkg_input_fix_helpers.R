#' Input fix wrappers
#'
#' @description
#' Functions to build fixes for use with \code{\link{bkg_add_input_fix}}.
#' 
#' \itemize{
#'  \item{\code{bkg_fix_remove()} removes a regular expression from the input.}
#'  \item{\code{bkg_fix_replace()} replaces a regular expression from the input.}
#'  \item{\code{bkg_fix_trim()} trims whitespace from the input.}
#' }
#'
#' @param pattern \code{[character]} One or more regex patterns (or plain
#' strings, if \code{fixed = TRUE}) to remove.
#' @param ignore.case,fixed \code{[logical]} Passed through to
#' \code{\link[base]{gsub}}.
#'
#' @returns A fix function usable with \code{\link{bkg_add_input_fix}}.
#' @export
#'
#' @examples
#' bkg_add_input_fix(place = bkg_fix_remove(c("^Landkreis ", "^Kreis ")))
bkg_fix_remove <- function(pattern, ignore.case = FALSE, fixed = FALSE) {
  function(x) {
    for (p in pattern) {
      x <- gsub(p, "", x, ignore.case = ignore.case, fixed = fixed, perl = TRUE)
    }
    x
  }
}


#' @param pattern \code{[character]} One or more regex patterns, or a
#' named character vector where the names are the patterns and the values
#' are the replacements (in which case \code{replacement} is not needed).
#' @param replacement \code{[character/NULL]} One replacement per pattern,
#' or a single replacement recycled for every pattern. Ignored (and can be
#' omitted) if \code{pattern} is a named vector.
#' @param ignore.case,fixed \code{[logical]} Passed through to
#' \code{\link[base]{gsub}}.
#'
#' @rdname bkg_fix_remove
#' @export
#'
#' @examples
#' # Two parallel vectors
#' bkg_add_input_fix(street = bkg_fix_replace(c("Str\\.$", "Weg\\.$"), c("stra\u00dfe", "weg")))
#'
#' # Same thing, as a single named vector
#' bkg_add_input_fix(street = bkg_fix_replace(c(
#'   "Str\\.$" = "stra\u00dfe",
#'   "Weg\\.$" = "weg"
#' )))
#'
#' # One replacement recycled across several patterns
#' bkg_add_input_fix(place = bkg_fix_replace(c("^Landkreis ", "^Kreis "), ""))
bkg_fix_replace <- function(pattern, replacement = NULL,
                            ignore.case = FALSE, fixed = FALSE) {
  if (!is.null(names(pattern)) && is.null(replacement)) {
    replacement <- unname(pattern)
    pattern <- names(pattern)
  }
  
  if (is.null(replacement)) {
    cli::cli_abort(paste(
      "{.arg replacement} must be supplied unless {.arg pattern} is a",
      "named vector."
    ))
  }
  
  if (length(replacement) == 1) {
    replacement <- rep(replacement, length(pattern))
  }
  
  if (length(pattern) != length(replacement)) {
    cli::cli_abort(paste(
      "{.arg pattern} and {.arg replacement} must have the same length",
      "(or {.arg replacement} must have length 1)."
    ))
  }
  
  function(x) {
    for (i in seq_along(pattern)) {
      x <- gsub(pattern[i], replacement[i], x,
                ignore.case = ignore.case, fixed = fixed)
    }
    x
  }
}


#' @param which \code{[character]} Passed through to
#' \code{\link[base]{trimws}}: \code{"both"}, \code{"left"}, or
#' \code{"right"}.
#'
#' @rdname bkg_fix_remove
#' @export
#'
#' @examples
#' bkg_add_input_fix(zip_code = bkg_fix_trim())
#' 
#' bkg_reset_input_fixes()
bkg_fix_trim <- function(which = "both") {
  function(x) trimws(x, which = which)
}