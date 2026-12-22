#' Match a place
#' 
#' @description
#' Place matching is the first step in \code{\link{bkg_geocode_offline}}.
#' Before addresses can be matched, addresses are filtered out that are not
#' needed by matching the place of the address. \code{bkg_match_place} allows
#' you to run and debug this stage of geocoding. Provide a zip code and/or a
#' place name and retrieve all places in which addresses would be searched.
#' 
#' @param zip,place \code{[character]}
#' 
#' Zip code and place name to provide for place matching. Either
#' can be \code{NULL}, but one has to be provided.
#' @inheritParams bkg_geocode_offline
#' 
#' @returns A tibble with one row per place in which
#' \code{\link{bkg_geocode_offline}} would search for addresses, with the
#' columns \code{zip}, \code{place}, \code{place_add} and \code{slug}, and
#' \code{stage}. \code{slug} is a normalized version of the place name used
#' as a partition key to match the respective database file. The stage is the
#' name of the tier in \code{search} at which the places are searched. The
#' data frame has no rows if no place matched.
#' 
#' @export
#' 
#' @examples
#' \dontrun{
#' # Find all place-zip combinations in a place
#' bkg_match_place(place = "Hallenberg")
#' 
#' # You can see the search plan in practice:
#' # The first four places match by both zip and place. These are tried
#' # first. If they don't yield an address match, the last place is used
#' # as a fallback because it only matches the place name.
#' bkg_match_place(zip = "59969", place = "Hallenberg")
#' 
#' # You can adjust the search plan to disallow fallbacks
#' bkg_match_place(
#'   place = "Hallenberg",
#'   search = bkg_search(bkg_tier("place", place = 3, street_search = "place"))
#' )
#' 
#' # Search all zip codes in a place
#' bkg_match_place(
#'   zip = "50939",
#'   search = bkg_search(bkg_tier("zip", zip_only = TRUE, street_search = "zip"))
#' )
#' }
bkg_match_place <- function(
  zip = NULL,
  place = NULL,
  db_path = bkg_db_path(),
  place_match_quality = 0.85,
  search = bkg_search("auto"),
  verbose = TRUE) {
  check_vector(place, "character", 1, allow_null = TRUE)
  check_vector(zip, "character", 1, allow_null = TRUE)
  check_database(db_path)
  check_range(place_match_quality, 0, 1)
  check_lgl(verbose)
  plan <- bkg_search(search)

  if (is.null(place) && is.null(zip)) {
    cli::cli_abort("`zip` and `place` cannot both be `NULL`. Provide either or both.")
  }

  .data <- data.frame(.iid = 1, zip = zip %||% NA, place = place %||% NA)

  con <- suppressMessages(DBI::dbConnect(duckdb::duckdb()))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  place_step <- function(d, tr) {
    bkg_match_places_ddb(
      d,
      ac = list(zip = "zip", place = "place"),
      db_path = db_path,
      place_match_quality = place_match_quality,
      block = list(place = tr$place, zip = tr$zip),
      zip_only = tr$zip_only,
      con = con,
      verbose = verbose
    )
  }

  res <- bkg_run_place_tiers(
    .data,
    plan,
    has_zip = !is.null(zip) && !is_blank(zip),
    has_place = !is.null(place) && !is_blank(place),
    place_step = place_step,
    verbose = verbose
  )
  bkg_searched_places(res, db_path, con)
}


# All places of the matched slugs that address matching would search.
bkg_searched_places <- function(res, db_path, con) {
  cols <- c("zip", "place", "place_add", "slug", "stage")
  if (!isTRUE(any(res$matched))) {
    return(stats::setNames(data.frame(matrix(character(), 0, 5)), cols))
  }
  ok <- res$matched %in% TRUE
  path <- file.path(db_path, "zip_places", "ga_zip_places.parquet")
  slugs <- unique(res$slug[ok])
  zips <- unique(res$zip[ok])
  ref <- DBI::dbGetQuery(con, sprintf(
    "SELECT DISTINCT zip_code AS zip, place, place_add, place_slug AS slug
     FROM read_parquet(%s) WHERE place_slug IN (%s)
     ORDER BY slug, zip, place_add",
    DBI::dbQuoteString(con, path),
    paste(DBI::dbQuoteString(con, slugs), collapse = ", ")
  ))
  ref$place_add[is.na(ref$place_add)] <- ""
  ss <- res$street_search
  in_zip <- ref$zip %in% zips
  if (ss == "zip") {
    ref <- ref[in_zip, ]
    ref$stage <- res$match_tier
  } else if (ss == "place") {
    ref$stage <- res$match_tier
  } else {
    ref$stage <- ifelse(in_zip, res$match_tier, "place")
  }
  ref <- ref[order(ref$stage != res$match_tier), cols]
  rownames(ref) <- NULL
  tibble::as_tibble(ref)
}


bkg_run_place_tiers <- function(
  todo,
  plan,
  has_zip = TRUE,
  has_place = TRUE,
  place_step,
  verbose = TRUE
) {
  all_ids <- todo$.iid
  first_try <- TRUE
  place <- list(place_matched_flag = FALSE)

  for (tr in plan) {
    if (isTRUE(place$place_matched_flag)) break
    if (!first_try) {
      cli("Retrying with tier {tr$name}.", type = "info")
    }

    i <- match(todo$.iid, all_ids)
    elig <- if (tr$zip_only) {
      has_zip[i]
    } else {
      has_place[i] & (is.na(tr$zip) | has_zip[i])
    }
    if (!any(elig)) next

    first_try <- FALSE
    place <- place_step(todo, tr)
    place$match_tier <- tr$name
    place$street_search <- tr$street_search
  }

  place <- list(
    zip = place$zip_code_matched,
    place = place$place_matched,
    slug = place$place_slug,
    score = place$total_score,
    matched = place$place_matched_flag,
    match_tier = place$match_tier,
    street_search = place$street_search
  )
  place
}
