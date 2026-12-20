#' @param street,house_number,zip_code,place \code{[function/formula/list]}
#'
#' Optional cleaning fix(es) for the respective address component. Each
#' fix can be written as a plain function (\code{function(x) ...}), a
#' compact one-sided formula (\code{~ ...}, with \code{.x}
#' standing in for the input), or built from the common patterns
#' \code{\link{bkg_fix_remove}}, \code{\link{bkg_fix_replace}}, and
#' \code{\link{bkg_fix_trim}}. Pass a single fix or a list of fixes.
#' If a list, the list names represent the fix names in
#' \code{bkg_input_fixes()}.
#' @param reset \code{[logical]}
#'
#' If \code{TRUE}, drops any custom fixes previously added (via this
#' function) for each component being set in this call -- back to just
#' the package's built-in fixes for that component -- before adding the
#' new fix(es). The built-in fixes themselves are never removed; this is
#' a shorthand for calling \link{bkg_reset_input_fixes} followed
#' by a normal \code{bkg_add_input_fix()} call. Only affects the
#' component(s) actually passed in this call. Defaults to \code{FALSE}.
#' @param position \code{[character/numeric]}
#'
#' Whether the new fix(es) run \code{"after"} (the default) or
#' \code{"before"} everything already registered for that component.
#' Can also be an integer specifying the position after which the
#' fix is inserted. Useful whenever a custom fix needs to see the
#' value \emph{before} another fix changes it.
#' @param example \code{[character/list/NULL]}
#'
#' Optional. If given, immediately prints a step-by-step trace (see
#' \code{\link{bkg_trace_input_fix}}) of the newly-registered fix(es)
#' applied to this example value -- so you see right away whether it did
#' what you expected, without a separate call. A bare string works when
#' fixes are registered for exactly one component in this call; use a
#' named list (\code{list(house_number = "12 10. St.")}) when registering
#' for several components at once. Defaults to \code{NULL} (no trace).
#'
#' @section Fix order:
#' A pattern written against the raw, unprocessed text can silently stop
#' matching if an earlier fix already changed it. This bites most often
#' with \code{house_number}: the built-in \code{clean_house_number_input()}
#' strips every space and period, so a pattern like \code{"[0-9][.] st[.]"}
#' (expecting a literal period/space) never matches, even though it looks
#' correct against the original data.
#' 
#' Use \code{position = "last"} to register a function before all other
#' fixes (including built-ins) within the component. You can also specify
#' the exact position at which the fix should be applied. For example,
#' \code{position = 2} always applies the specified fix second in the
#' fix order.
#' 
#' Use \code{bkg_trace_input_fix()} to see exactly how the fix order affects
#' your input at each step.
#'
#' @returns \code{bkg_add_input_fix()} returns \code{NULL}, invisibly.
#' Called for its side effect of registering the fix(es).
#'
#' @encoding UTF-8
#' @export
#' @rdname bkg_input_fixes
#' 
#' @examples
#' \dontrun{
#' # Plain function
#' bkg_add_input_fix(street = function(x) gsub("Str\\.?$", "stra\u00dfe", x))
#' 
#' # Fix registry is updated
#' bkg_input_fixes("street")
#'
#' # Same thing, as a formula
#' bkg_add_input_fix(street = ~ gsub("Str\\.?$", "stra\u00dfe", .x))
#'
#' # Same thing again, using the remove/replace helpers, plus removing
#' # several other patterns in one call
#' bkg_add_input_fix(
#'   place = list(
#'     bkg_fix_remove(c("^Landkreis ", "^Kreis ")),
#'     bkg_fix_trim()
#'   )
#' )
#'
#' # Any of function, formula, or helper can be mixed in the same list
#' bkg_add_input_fix(
#'   place = list(
#'     bkg_fix_remove("^Landkreis "),
#'     ~ gsub("\\s+", " ", .x),
#'     function(x) trimws(x)
#'   )
#' )
#'
#' # Fixes for two different components at once
#' bkg_add_input_fix(
#'   place = bkg_fix_remove("^Landkreis "),
#'   zip_code = bkg_fix_trim()
#' )
#'
#' # Drop any custom fixes previously added for "street" (built-ins stay),
#' # then add just this one fix on top of the defaults
#' bkg_add_input_fix(street = ~ trimws(.x), reset = TRUE)
#'
#' # Strip a trailing floor number (e.g. "12 10. St.") BEFORE the built-in
#' # clean_house_number_input() removes the whitespace/period that
#' # unambiguously separates it from the house number
#' bkg_add_input_fix(
#'   house_number = ~ gsub("\\s+[0-9]+\\.?\\s*st\\.?\\s*$", "", .x, ignore.case = TRUE),
#'   position = "before"
#' )
#'
#' # Same fix, with an immediate trace of the result -- no separate
#' # bkg_trace_input_fix() call needed
#' bkg_add_input_fix(
#'   house_number = ~ gsub("\\s+[0-9]+\\.?\\s*st\\.?\\s*$", "", .x, ignore.case = TRUE),
#'   position = "before",
#'   example = "12 10. St."
#' )
#' }
bkg_add_input_fix <- function(
  street = NULL,
  house_number = NULL,
  zip_code = NULL,
  place = NULL,
  reset = FALSE,
  position = "last",
  example = NULL
) {
  check_lgl(reset)
  check_vector(position, ptype = c("character", "numeric"), size = 1)
  if (is.character(position)) {
    position <- match.arg(position, c("first", "last"))
  } else {
    check_range(position, min = 1)
  }
  
  fixes <- drop_null(list(
    street = street, house_number = house_number,
    zip_code = zip_code, place = place
  ))
  
  # Normalize each argument to a list, whether the user passed a single
  # bare function/formula or already a list of several.
  fixes <- lapply(fixes, function(fix) {
    if (is.function(fix) || inherits(fix, "formula")) list(fix) else fix
  })
  
  for (component in names(fixes)) {
    component_fixes <- fixes[[component]]
    
    if (!is.list(component_fixes)) {
      cli::cli_abort(paste(
        "{.arg {component}} must be a function, a formula, or a list of",
        "functions/formulas."
      ))
    }
    
    if (isTRUE(reset)) {
      .bkg_input_fixes[[component]] <- .bkg_default_input_fixes()[[component]]
    }
    
    new_fns <- lapply(component_fixes, function(x) {
      rlang::as_function(
        x,
        env = rlang::empty_env(),
        arg = deparse1(x),
        call = NULL
      )
    })
    
    # Append new fixes to registry
    pos <- switch(
      as.character(position),
      first = 0,
      last = length(.bkg_input_fixes[[component]]),
      position - 1
    )
    old_reg <- get(component, envir = .bkg_input_fixes)
    new_fns <- new_input_fix_component(new_fns)
    new_reg <- append(old_reg, new_fns, after = pos)
    assign(component, new_reg, envir = .bkg_input_fixes)
  }
  
  if (!is.null(example)) {
    if (!is.list(example)) {
      example <- list(example)
    }
    
    if (!has_names(example)) {
      # Only unambiguous when exactly one component is being touched --
      # e.g. example = "12 10. St." or example = list("12 10. St.") are
      # both fine then, and treated the same way.
      if (length(fixes) != 1 || length(example) != 1) {
        cli::cli_abort(paste(
          "{.arg example} must be a NAMED list (one entry per component)",
          "when fixes are registered for more than one component in the",
          "same call -- e.g. {.code example = list(house_number = \"12 10. St.\")}."
        ))
      }
      example <- stats::setNames(example, names(fixes))
    }
    
    unknown_examples <- setdiff(names(example), names(fixes))
    if (length(unknown_examples)) {
      cli::cli_abort(paste(
        "{.arg example} name{?s} {.val {unknown_examples}} don't match any",
        "component being set in this call ({.val {names(fixes)}})."
      ))
    }
    
    for (component in intersect(names(fixes), names(example))) {
      cli("Trace for {.val {component}}", type = "h3")
      bkg_trace_input_fix(example[[component]], component)
    }
  }
  
  invisible(NULL)
}


#' @returns \code{bkg_reset_input_fixes} returns \code{NULL}, invisibly.
#' @rdname bkg_input_fixes
#' 
#' @encoding UTF-8
#' @export
#' 
#' @examples
#' bkg_add_input_fix(street = function(x) gsub("Str\\.?$", "stra\u00dfe", x))
#' bkg_reset_input_fixes() # back to just the built-in fixes
#' 
#' bkg_add_input_fix(place = function(x) gsub("^Landkreis ", "", x))
#' bkg_reset_input_fixes("place") # reset only one component
bkg_reset_input_fixes <- function(component = NULL) {
  valid <- c("street", "house_number", "zip_code", "place")
  
  if (is.null(component)) {
    component <- valid
  } else {
    component <- match.arg(component, valid, several.ok = TRUE)
  }
  
  defaults <- .bkg_default_input_fixes()
  for (comp in component) {
    .bkg_input_fixes[[comp]] <- defaults[[comp]]
  }
  
  invisible(NULL)
}


#' @param tracer \code{[character]} A single example value (a short vector
#' also works, but the printed trace is easiest to read for one value
#' at a time).
#'
#' @returns \code{bkg_trace_input_fix()} returns the final, fully-fixed value,
#' invisibly. Called mainly for its printed side effect.
#' 
#' @section Input tracing: 
#' \code{bkg_trace_input_fix()} applies each fix registered for one component
#' in order to a provided example value (or the "tracer"). It prints the value
#' after each step so you can understand what each fix does. Since input fixes
#' are evaluated in their specified order, this can be really useful to debug
#' pre-processing of geocoding when you sense that there is something not right.
#'
#' @examples
#' \dontrun{
#' # Input tracing lets you preview how a value would be fixed during geocoding
#' bkg_trace_input_fix("12 1. St.", "house_number")
#' #> Start:                          "12 1. St."
#' #> 1. clean_house_number_input:    "12 1. St." -> "121St"
#' #> 2. collapse_house_number_range: "121St" -> "121St" (no change)
#' #> 3. custom fix #1:               "121St" -> "121St" (no change)
#' }
#'
#' @rdname bkg_input_fixes
#' @encoding UTF-8
#' @export
bkg_trace_input_fix <- function(tracer, component) {
  component <- match.arg(component, c("street", "house_number", "zip_code", "place"))
  fixes <- .bkg_input_fixes[[component]]
  
  if (!length(fixes)) {
    cli("No fixes registered for {.val {component}}.")
    return(invisible(tracer))
  }
  
  fix_names <- names(fixes)
  if (is.null(fix_names)) fix_names <- character(length(fixes))
  unnamed <- fix_names == ""
  fix_names[unnamed] <- paste0("custom fix #", seq_along(fixes))[unnamed]
  
  cur <- tracer
  cli("Start: {.val {cur}}")
  for (i in seq_along(fixes)) {
    new <- fixes[[i]](cur)
    note <- if (identical(new, cur)) " (no change)" else ""
    cli("{i}. {fix_names[i]}: {.val {cur}} -> {.val {new}}{note}")
    cur <- new
  }
  
  invisible(cur)
}