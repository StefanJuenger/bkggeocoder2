#' Input cleaning fixes
#' 
#' @description Register one or more functions that clean a raw address
#' component before matching, in addition to (after) the package's
#' built-in fixes. Each fix must take a character vector and return a
#' character vector of the same length. Registered fixes apply to every
#' subsequent call of \code{\link{bkg_geocode_offline}} in the current R
#' session.
#' 
#' \itemize{
#'  \item{\code{bkg_add_input_fix()} adds input fixes.}
#'  \item{\code{bkg_reset_input_fixes()} removes all custom fixes and restores the default ones.}
#'  \item{\code{bkg_trace_input_fix()} tests a fix registry by tracing a provided value.}
#'  \item{\code{bkg_input_fixes()} returns all currently registered fixes.}
#' }
#' 
#' Fixes run in the order they are registered in \code{bkg_input_fixes()}.
#' 
#' @param component \code{[character]} One of \code{"street"},
#' \code{"house_number"}, \code{"zip_code"}, \code{"place"}.
#' For \code{bkg_input_fixes()} and \code{bkg_reset_input_fixes()}, can
#' also be \code{NULL}, in which case the entire registry is reset / returned.
#' 
#' @returns \code{bkg_input_fixes()} returns an environment of class \code{bkg_input_fixes}
#' or an object of class \code{bkg_input_fix_component} if \code{component} is not \code{NULL}.
#' 
#' @export
#' 
#' @examples
#' # default fixes
#' bkg_input_fixes()
#' bkg_input_fixes("street")
#' 
bkg_input_fixes <- function(component = NULL) {
  registry <- .bkg_input_fixes
  class(registry) <- "bkg_input_fixes"

  if (!is.null(component)) {
    component <- match.arg(component, c("street", "house_number", "zip_code", "place"))
    obj <- get(component, envir = registry)
  } else {
    obj <- registry
  }

  obj
}


new_input_fix_component <- function(...) {
  if (...length() == 1 && is.list(..1)) {
    obj <- ..1
  } else {
    obj <- list(...)
  }

  class(obj) <- "bkg_input_fix_component"
  obj
}


.bkg_default_input_fixes <- function() {
  list(
    street = new_input_fix_component(
      expand_street_abbreviation = expand_street_abbreviation,
      expand_street_abbreviation_broad = expand_street_abbreviation_broad
    ),
    house_number = new_input_fix_component(
      clean_house_number_input = clean_house_number_input,
      collapse_house_number_range = collapse_house_number_range
    ),
    place = new_input_fix_component(
      strip_place_suffix = strip_place_suffix
    ),
    zip_code = new_input_fix_component()
  )
}


#' @export
print.bkg_input_fixes <- function(x, ...) {
  cat(format(x, ...), "\n")
}


#' @export
format.bkg_input_fixes <- function(x, ...) {
  cols <- c("street", "house_number", "zip_code", "place") 
  fmt <- lapply(cols, function(nm) {
    msg <- get(nm, envir = x)
    msg <- format(msg, compact = TRUE)
    glue::glue("{nm}: {msg}")
  })
  paste(fmt, collapse = "\n")
}


#' @export
print.bkg_input_fix_component <- function(x, ...) {
  cat(format(x, ...), "\n")
  invisible(x)
}


#' @export
format.bkg_input_fix_component <- function(x, compact = FALSE, ...) {
  if (!length(x)) {
    msg <- cli::col_blue("No fixes registered.")
  } else if (compact) {
    msg <- cli::col_blue(cli::format_inline("{length(x)} fix{?es} registered."))
  } else {
    msg <- lapply(seq_along(x), function(i) {
      nm <- names(x)[i]
      no_name <- is_blank(names(x))
      is_unnamed <- is.null(nm) || is_blank(nm)

      if (is_unnamed) {
        nm <- "Unnamed fix"
        no <- cumsum(no_name)
        if (max(no) > 1) {
          nm <- paste(nm, no[i])
        }
      }

      nm <- cli::style_bold(nm)
      nm <- glue::glue("Fix {i}: {nm}\n", .trim = FALSE)
      fun <- unclass(x[[i]])
      srcref <- utils::getSrcref(fun) %||% deparse(fun)
      body <- cli::code_highlight(as.character(srcref))
      body <- paste(body, collapse = "\n")
      paste0(nm, body)
    })
    msg <- paste(msg, collapse = "\n\n")
  }

  msg
}


#' @export
c.bkg_input_fix_component <- function(...) {
  x <- NextMethod()
  class(x) <- "bkg_input_fix_component"
  x
}


#' @export
`[.bkg_input_fix_component` <- function(x, i, ...) {
  x <- NextMethod()
  class(x) <- "bkg_input_fix_component"
  x
}