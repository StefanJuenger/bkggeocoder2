


#' Strip formatting noise from a raw house number input
#'
#' @description Removes whitespace and periods that sometimes end up in
#' user-entered house numbers (e.g. "10 a", "10."), which would otherwise
#' lower the match score for no good reason -- unlike
#' \code{\link{collapse_house_number_range}}, this loses no real
#' information, so its result is used both for matching AND as the
#' displayed input value.
#'
#' @param x \code{[character]}
#'
#' @returns \code{[character]}
#'
#' @noRd
clean_house_number_input <- function(x) {
  gsub("[[:space:].]", "", x)
}

#' Strip a "Ortsteil" (OT) suffix from a raw place input
#'
#' @description Some address data sets append the district/sub-locality as
#' a suffix to the place name (e.g. "Musterstadt OT Nebendorf" or
#' "Musterstadt (OT Nebendorf)"), which is noise for place matching against
#' the official place name. This loses no information that
#' \code{\link{bkg_geocode_offline}} otherwise uses, so its result is used
#' both for matching AND as the displayed input value.
#'
#' @param x \code{[character]}
#'
#' @returns \code{[character]}
#'
#' @noRd
strip_place_suffix <- function(x) {
  x <- gsub(" \\(OT.*", "", x)
  x <- gsub(" OT.*", "", x)
  x
}

#' Expand abbreviated "str"/"str." to "strasse"
#'
#' @description Handles both "Hauptstr. 5" (abbreviation followed by
#' whitespace) and "Hauptstr"/"Hauptstr." (abbreviation at the very end of
#' the string, e.g. when street and house number are given in separate
#' columns). Old spellings ("strasse"/"Strasse") don't need separate
#' handling here: \code{nk()} further downstream already treats "ss" (its
#' escaped/transliterated form of sharp s) as equivalent for comparison, so
#' both spellings compare equally without any extra normalization at this
#' stage.
#'
#' @param x \code{[character]}
#'
#' @returns \code{[character]}
#'
#' @noRd
expand_street_abbreviation <- function(x) {
  gsub("str\\.?(?=$|\\s)", "stra\u00dfe", x, ignore.case = TRUE, perl = TRUE)
}

#' Expand trailing "tr"/"tr." street abbreviations (broad form) and trim
#' whitespace
#'
#' @description A second, more permissive pass at the same "str"/"str."
#' abbreviation \code{\link{expand_street_abbreviation}} already handles.
#' Where that function requires the abbreviation to be followed by
#' whitespace or the end of the string, this one matches "tr." anywhere
#' in the string, and a trailing "tr" without a period -- relying on the
#' fact that the German abbreviation is always spelled with a leading
#' "s" ("str."), which the replacement leaves untouched, so it only ever
#' needs to supply the "trasse"/"tra\u00dfe" part. In practice this mostly
#' runs as a no-op, since \code{expand_street_abbreviation()} (registered
#' before this one, see \code{.bkg_input_fixes}) already catches the
#' common cases -- it exists for the raw forms that lookahead misses
#' (e.g. an abbreviation followed directly by punctuation other than
#' whitespace). Also trims stray leading/trailing whitespace, which the
#' raw input occasionally carries.
#'
#' @param x \code{[character]}
#'
#' @returns \code{[character]}
#'
#' @noRd
expand_street_abbreviation_broad <- function(x) {
  x <- trimws(x)
  x <- gsub("tr\\.", "tra\u00dfe", x)
  x <- gsub("tr$", "tra\u00dfe", x)
  x
}

#' Collapse a house number range down to its first number
#'
#' @description House number ranges (e.g. "13-15") don't exist as a single
#' row in the reference data -- only the individual house numbers "13",
#' "14", "15" do. For MATCHING purposes, a range needs to be collapsed down
#' to its first number (mirroring how such ranges have always been
#' resolved); comparing the full range string via jaro_winkler instead can
#' match an unrelated house number that happens to share many characters
#' with the range string (e.g. "13-15" is closer to "135" than to "13" in
#' pure character-overlap terms). Inputs that are not a range (a plain
#' number, a number with a letter suffix, or a number with a "/"-style
#' affix) are returned unchanged.
#'
#' @param x \code{[character]} Raw house number input.
#'
#' @returns \code{[character]} \code{x}, with any range collapsed to its
#' first number.
#'
#' @noRd
collapse_house_number_range <- function(x) {
  gsub(
    "^([0-9]+[a-zA-Z]?)\\s*[-\u2013]\\s*[0-9]+[a-zA-Z]?$",
    "\\1",
    x
  )
}


#' Remove one or several patterns from an address component
#'
#' @description Builds a fix (for use with \code{\link{bkg_add_input_fix}})
#' that removes every occurrence of one or more regex patterns. Multiple
#' patterns are removed in the order given, all within a single fix --
#' equivalent to chaining several \code{gsub(pattern, "", x)} calls, but
#' without writing out a custom function.
#'
#' @param pattern \code{[character]} One or more regex patterns (or plain
#' strings, if \code{fixed = TRUE}) to remove.
#' @param ignore.case,fixed \code{[logical]} Passed through to
#' \code{\link[base]{gsub}}.
#'
#' @returns \code{[function]} A fix usable with
#' \code{\link{bkg_add_input_fix}}.
#'
#' @examples
#' \dontrun{
#' bkg_add_input_fix(place = bkg_fix_remove(c("^Landkreis ", "^Kreis ")))
#' }
#'
#' @export
bkg_fix_remove <- function(pattern, ignore.case = FALSE, fixed = FALSE) {
  function(x) {
    for (p in pattern) {
      x <- gsub(p, "", x, ignore.case = ignore.case, fixed = fixed, perl = TRUE)
    }
    x
  }
}

#' Replace one or several patterns in an address component
#'
#' @description Builds a fix (for use with \code{\link{bkg_add_input_fix}})
#' that replaces one or more regex patterns with corresponding
#' replacements, applied in order within a single fix. Patterns and
#' replacements can be given either as two separate vectors, or as a
#' single named vector (\code{c(pattern = replacement, ...)}) -- whichever
#' reads more naturally for the case at hand.
#'
#' @param pattern \code{[character]} One or more regex patterns, or a
#' named character vector where the names are the patterns and the values
#' are the replacements (in which case \code{replacement} is not needed).
#' @param replacement \code{[character/NULL]} One replacement per pattern,
#' or a single replacement recycled for every pattern. Ignored (and can be
#' omitted) if \code{pattern} is a named vector.
#' @param ignore.case,fixed \code{[logical]} Passed through to
#' \code{\link[base]{gsub}}.
#'
#' @returns \code{[function]} A fix usable with
#' \code{\link{bkg_add_input_fix}}.
#'
#' @examples
#' \dontrun{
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
#' }
#'
#' @export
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

#' Trim whitespace from an address component
#'
#' @description Builds a fix (for use with \code{\link{bkg_add_input_fix}})
#' that trims leading/trailing whitespace. A thin wrapper around
#' \code{\link[base]{trimws}}, provided mainly so \code{trim} sits
#' alongside \code{\link{bkg_fix_remove}}/\code{\link{bkg_fix_replace}} as
#' a common, named building block instead of a one-off custom function.
#'
#' @param which \code{[character]} Passed through to
#' \code{\link[base]{trimws}}: \code{"both"}, \code{"left"}, or
#' \code{"right"}.
#'
#' @returns \code{[function]} A fix usable with
#' \code{\link{bkg_add_input_fix}}.
#'
#' @examples
#' \dontrun{
#' bkg_add_input_fix(zip_code = bkg_fix_trim())
#' }
#'
#' @export
bkg_fix_trim <- function(which = "both") {
  function(x) trimws(x, which = which)
}


#' Apply all registered fixes for one address component, in order
#'
#' @param x \code{[character]} Raw values for the given component.
#' @param component \code{[character]} One of \code{"street"},
#' \code{"house_number"}, \code{"zip_code"}, \code{"place"}.
#'
#' @returns \code{[character]}
#'
#' @noRd
apply_input_fixes <- function(x, component) {
  for (fix in .bkg_input_fixes[[component]]) {
    x <- fix(x)
  }
  x
}


#' Split a combined street and house number string
#'
#' @description Used when street and house number are passed in a single
#' column. The house number is a trailing number (optionally with a letter
#' suffix or a range) at the very end of the string, so digits inside street
#' names ("Stra\u00dfe des 17. Juni") stay part of the street. Mannheim
#' squares ("A 1, 3") keep their letter-digit block as street.
#'
#' @param x \code{[character]}
#'
#' @returns \code{[data.frame]} with columns \code{street} and \code{house}
#' (\code{NA} if no house number was found).
#'
#' @noRd
split_street_house <- function(x) {
  x <- trimws(as.character(x))
  street <- x
  house <- rep(NA_character_, length(x))
  
  sq_re <- "^([A-Ua-u]\\s*\\d{1,2})(?!\\d)(?:\\s*,\\s*|\\s+)?(\\d.*)?$"
  sq <- !is.na(x) & grepl(sq_re, x, perl = TRUE)
  street[sq] <- sub(sq_re, "\\1", x[sq], perl = TRUE)
  hs <- trimws(sub(sq_re, "\\2", x[sq], perl = TRUE))
  house[sq] <- ifelse(nzchar(hs), hs, NA_character_)
  
  hn_re <- paste0(
    "(?:\\s+|(?<=\\.))\\d+\\s*[a-zA-Z]?",
    "(?:\\s*[-/\u2013]\\s*\\d+\\s*[a-zA-Z]?)?\\s*$"
  )
  m <- regexpr(hn_re, x, perl = TRUE)
  has <- !sq & !is.na(x) & m > 0
  street[has] <- trimws(substr(x[has], 1, m[has] - 1))
  house[has] <- trimws(substring(x[has], m[has]))
  
  # Nothing left as street means the whole string was just a number
  none <- has & !nzchar(street)
  street[none] <- x[none]
  house[none] <- NA_character_
  
  data.frame(street = street, house = house, stringsAsFactors = FALSE)
}
