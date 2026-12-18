#' Define a plan for place matching
#'
#' Tiers are tried in the order given. Each tier only works on rows that no
#' earlier tier could match. A tier describes how candidate places are found
#' for rows that earlier tiers could not match, and where streets are searched
#' afterwards. Combine tiers with \code{\link{bkg_search}} and pass the result
#' to the \code{search} argument of \code{\link{bkg_geocode_offline}}.
#'
#' @param ... One or more objects created by \code{bkg_tier}. Can also be
#' one of \code{"auto"}, \code{"strict"}, or \code{"place"}.
#' \code{"auto"} moves on for rows that could not be matched: (1) place name
#' and zip code together, (2) place name only, which helps if the zip code
#' is wrong, and (3) zip code only, which helps if the place name is wrong
#' (only zip codes belonging to a single place are used). Street matching
#' then runs within the matched zip code and, if that fails, within the entire
#' place. \code{"strict"} only uses tier 1 and searches streets within the
#' matched zip code. \code{"place"} matches on the place name only and searches
#' the entire place, ignoring zip codes.
#' @param name \code{[character]}
#'
#' Label stored in the column \code{match_tier} of the results.
#' @param zip,place \code{[integer]}
#'
#' Number of leading characters of the zip code and place name used as
#' blocking keys when looking for candidate places. Only candidates sharing
#' these characters with the input are compared. \code{NA} means the key is
#' not used. At least one of them must be set unless \code{zip_only = TRUE}.
#' @param zip_only \code{[logical]}
#'
#' If \code{TRUE}, the place name is ignored and the full zip code is used
#' instead. Only zip codes belonging to exactly one place are considered.
#' \code{zip} and \code{place} are ignored in this case.
#' @param street_search \code{[character]}
#'
#' Where streets are searched once a place is found: \code{"zip"} (only in the
#' matched zip code), \code{"place"} (in the entire place) or
#' \code{"zip_then_place"} (matched zip code first, entire place for streets
#' that are not found there).
#'
#' @returns An object of class \code{bkg_search} that can be passed to the
#' \code{search} argument of \code{\link{bkg_geocode_offline}}.
#' \code{bkg_tier} returns an object of class \code{bkg_tier}.
#' @seealso \code{\link{bkg_tier}}
#' @examples
#' bkg_tier("zip+place", zip = 3)
#' bkg_tier("zip", zip_only = TRUE, street_search = "place")
#' 
#' bkg_search(
#'   bkg_tier("zip+place", zip = 3, street_search = "zip_then_place"),
#'   bkg_tier("place", place = 3, street_search = "place")
#' )
#'
#' @export
bkg_search <- function(...) {
  tiers <- list(...)
  
  if (!length(tiers)) {
    cli::cli_abort("At least one tier is required.")
  }

  if (length(tiers) == 1 && inherits(tiers[[1]], "bkg_search")) {
    return(tiers[[1]])
  }

  if (length(tiers) == 1 && is.character(tiers[[1]])) {
    kw <- tiers[[1]]
    allowed <- c("auto", "strict", "place")
    if (!kw %in% allowed) {
      cli::cli_abort("If a keyword is provided, it must be one of {allowed}.")
    }
    
    return(bkg_search_plan(kw))
  }

  if (!all(vapply(tiers, inherits, logical(1), what = "bkg_tier"))) {
    cli::cli_abort("All arguments must be created with {.fn bkg_tier}.")
  }
  nms <- vapply(tiers, `[[`, character(1), "name")
  if (anyDuplicated(nms)) {
    cli::cli_abort("Tier names must be unique.")
  }
  
  structure(tiers, class = "bkg_search")
}


#' @rdname bkg_search
#' @export
bkg_tier <- function(
    name,
    zip = NA,
    place = NA,
    zip_only = FALSE,
    street_search = c("zip", "place", "zip_then_place")
) {
  street_search <- match.arg(street_search)
  
  if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(name)) {
    cli::cli_abort("{.arg name} must be a single non-empty string.")
  }
  if (!is.logical(zip_only) || length(zip_only) != 1 || is.na(zip_only)) {
    cli::cli_abort("{.arg zip_only} must be {.code TRUE} or {.code FALSE}.")
  }
  
  check_len <- function(x, arg) {
    ok <- length(x) == 1 &&
      (is.na(x) || (is.numeric(x) && x >= 1 && x == round(x)))
    if (!ok) {
      cli::cli_abort(
        "{.arg {arg}} must be a single positive whole number or {.code NA}."
      )
    }
    as.integer(x)
  }
  zip <- check_len(zip, "zip")
  place <- check_len(place, "place")
  
  if (zip_only) {
    zip <- 5L
    place <- NA_integer_
  } else if (is.na(zip) && is.na(place)) {
    cli::cli_abort(
      "At least one of {.arg zip} and {.arg place} must be set."
    )
  }
  
  structure(
    list(
      name = name,
      zip = zip,
      place = place,
      zip_only = zip_only,
      street_search = street_search
    ),
    class = "bkg_tier"
  )
}


#' @export
print.bkg_tier <- function(x, ...) {
  key <- function(v) if (is.na(v)) "-" else v
  cli::cli_text(
    "Tier {.val {x$name}}: ",
    if (x$zip_only) {
      "zip code only"
    } else {
      "blocking on zip = {key(x$zip)}, place = {key(x$place)}"
    },
    ", streets searched by {.val {x$street_search}}"
  )
  invisible(x)
}

#' @export
print.bkg_search <- function(x, ...) {
  cli::cli_text("Search plan with {length(x)} tier{?s}:")
  for (tr in x) print(tr)
  invisible(x)
}

# Presets used by bkg_geocode_offline(search = ...)
bkg_search_plan <- function(search) {
  if (inherits(search, "bkg_search")) {
    return(search)
  }
  switch(
    search,
    strict = bkg_search(
      bkg_tier("zip+place", zip = 3, street_search = "zip")
    ),
    place = bkg_search(
      bkg_tier("place", place = 3, street_search = "place")
    ),
    auto = bkg_search(
      bkg_tier("zip+place", zip = 3, street_search = "zip_then_place"),
      bkg_tier("place", place = 3, street_search = "place"),
      bkg_tier("zip", zip_only = TRUE, street_search = "place")
    )
  )
}
