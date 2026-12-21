# Public entry point for offline geocoding. The internal steps it orchestrates
# live in bkg_match_places.R, bkg_match_addresses.R and bkg_clean_matches.R.
#' Geocoding of multiple addresses (offline, local database)
#'
#' @description Geocoding of multiple addresses using record linkage against
#' a local address/coordinate database (built from BKG data via
#' \code{\link{bkg_update_database}}). Unlike previous versions of this
#' package, this function works entirely offline against a local Parquet
#' database -- no server connection is required.
#'
#' @param .data \code{[data.frame]}
#'
#' Dataframe containing address data. The dataframe must contain columns
#' carrying the street name, house number, zip code and municipality name.
#' The corresponding column names or indices can be specified using the
#' \code{cols} argument. The zip code or the place name (but not both) may
#' be missing for individual rows. Such rows are matched on the available
#' component only.
#' @param cols \code{[numeric/character]}
#'
#' Named or unnamed vector of names or indices of the columns containing
#' relevant geocoding information. Must be of length 2, 3, or 4. The default is
#' to interpret the first four columns as street, house, number, zip code, and
#' municipality (in this order). If length-3, the first column is interpreted as
#' a single character string containing street and house number. If the zip code
#' or place is also left out, the vector is required to be named. Some examples:
#' 
#' \itemize{
#'  \item{\code{1:4}: Street, house, zip, place -- in this order}
#'  \item{\code{1:3}: Street and house number in a single column}
#'  \item{\code{c("street", "house", "zip", "place")}: Specified as column names}
#'  \item{\code{c(street = 1, house = 4, zip = 3, place = 2)}: Specified using vector names}
#'  \item{\code{c(street = 1, place = 2)}: House number and zip code left out}
#' }
#' @param db_path \code{[character]}
#'
#' Path to the local Parquet address database (as created/refreshed by
#' \code{\link{bkg_update_database}}). Defaults to the standard local data
#' location returned by \code{\link{bkg_db_path}} -- most users should not
#' need to change this.
#' @param join_with_original \code{[logical]}
#'
#' Whether the input data should be joined with the output data. If
#' \code{FALSE}, input data is discarded. Defaults to \code{TRUE}.
#' @param crs \code{[various]}
#'
#' Any kind of object that can be parsed by \code{\link[sf]{st_crs}} that the
#' output data should be transformed to (e.g. EPSG code, WKT/PROJ4 character
#' string or object of class \code{crs}). Defaults to EPSG:3035.
#' @param identifiers \code{[character/logical]}
#'
#' Territorial identifiers to be included in the output. Can be one or
#' several of \code{"rs"}, \code{"nuts"} and \code{"inspire"}. \code{"rs"} is
#' short for Regionalschluessel and includes all variations of the official
#' municipality key of Germany. \code{"nuts"} includes all NUTS codes from
#' NUTS-1 to NUTS-3. \code{"inspire"} includes identifiers for the 100m and
#' 1km INSPIRE grids. If \code{TRUE}, includes all of the aforementioned
#' identifiers.
#' @param place_match_quality \code{[numeric]}
#'
#' Targeted quality of the place-matching step, corresponding to the
#' posterior probability used to determine a place match.
#' @param hierarchical_weight \code{[numeric]}
#'
#' Exponent that controls how strongly individual score components influence
#' the overall geocoding score. The final score is computed as
#' \code{place_score^hierarchical_weight * street_score^hierarchical_weight * house_number_score^hierarchical_weight}.
#' Lower values are more lenient towards imperfect matches (e.g. minor
#' spelling variations or house number additions like "1b" matched to "1"),
#' while higher values penalize them more strongly. Defaults to \code{0.5}.
#' @param house_number_penalty \code{[numeric]}
#'
#' Penalty subtracted from the house-number score if the input and matched
#' house number differ and no numeric distance was scored (for example
#' when a house number is not numeric or differs only by its suffix). Defaults to \code{0.1}.
#' @param house_number_decay \code{[numeric]}
#'
#' Score lost per unit of numeric distance between the input and matched
#' house number. The house-number score is the larger of the string similarity
#' and \code{1 - house_number_decay * abs(difference)}. Defaults to
#' \code{0.02}.
#' @param tokenize \code{[logical]}
#'
#' Whether streets should additionally be matched by their words. Streets are
#' split into tokens that are weighted by their rarity within the place
#' (inverse document frequency), so distinctive words are weighted more
#' and common words are weigted less. See section "Tokenization" below.
#' Defaults to \code{FALSE.}
#' @param search \code{[character/bkg_search]}
#' 
#' How place names and zip codes are used to find candidate addresses.
#' Can be an object created by \code{\link{bkg_search}} or an object
#' that can be parsed by \code{\link{bkg_search}}.
#' 
#' \code{"auto"} (default) works in tiers and only moves on for rows that
#' could not be matched: (1) place name and zip code together, (2) place name
#' only, which helps if the zip code is wrong, and (3) zip code only, which
#' helps if the place name is wrong (only zip codes belonging to a single
#' place are used). Street matching then runs within the matched zip code
#' and, if that fails, within the entire place. \code{"strict"} only uses
#' tier 1 and searches streets within the matched zip code. \code{"place"}
#' matches on the place name only and searches the entire place, ignoring zip
#' codes. For full control, pass a custom plan created with
#' \code{\link{bkg_search}} and \code{\link{bkg_tier}}. The tier that
#' produced each result is recorded in the column \code{match_tier}.
#' @param verbose \code{[logical]}
#'
#' Whether to print informative messages and progress bars during the
#' geocoding process.
#'
#' @returns Returns an \code{sf} dataframe of class \code{GeocodingResults}
#' with the same number of rows as the input data. Each row contains the
#' geocoding result with score columns (\code{score}, \code{place_score},
#' \code{street_score}, \code{house_number_score}) and matched address
#' components. Rows where the place could not be matched have \code{NA}
#' scores and empty geometries. The column \code{match_tier} states which
#' matching tier succeeded (\code{"zip+place"}, \code{"place"} or
#' \code{"zip"}) and \code{fail_reason} why a row could not be matched. A summary of unmatched places is available
#' via \code{attr(result, "unmatched_places")}. Please note that original
#' columns retrieve the suffix \code{"_input"}.
#'
#' @details The function first matches the zip code and place information
#' from the data against the official names in the local address database
#' (first round of record linkage). This is done to filter out address
#' datasets that are not needed and lower the data size. You can play with
#' the quality by adjusting the \code{place_match_quality} parameter. In a
#' second step, the input addresses together with the matched results are
#' then again matched against the addresses in the local database (second
#' round of record linkage), using \code{\link[duckdb]{duckdb}}'s
#' \code{jaro_winkler_similarity()}. Again, you can play with the quality by
#' adjusting the \code{hierarchical_weight} parameter.
#'
#' The overall quality of the geocoding can be evaluated by looking at the
#' values of the column \code{score} (ranging from 0 to 1). In general, a
#' score above 0.9 can be considered a good match. If the score falls below
#' 0.8, the result might be questionable.
#' 
#' @section Tokenization: 
#' When \code{tokenize = TRUE}, street names are tokenized first, that is,
#' split into words. Each words is weighted based on its rarity or
#' uniqueness within the matched place using inverse document frequency (IDF).
#' The street score is the weighted overlap of words. The Jaro-Winkler
#' similarity is only used instead for near-identical strings (0.9 or higher).
#' Initials such as "A." match any word starting with that letter, but they
#' only explain away a word of the candidate and never count as evidence for
#' it. Words that exist in the place are only matched exactly, because they
#' cannot be misspellings of other words. Misspelled words are matched fuzzily.
#' 
#' Tokenization is superior to character matching in two cases. First, if
#' street names consist of abbreviated names. Token matching is able to
#' seperate ambiguous tokens from important tokens and can thus focus on the
#' relevant parts of a street name. Second, if street names contain additional
#' or reordered tokens. This can be the case with messy data, e.g., when
#' addresses are recorded by hand.
#' 
#' Tokenization is designed to be opt-in. It is disabled by default because it
#' comes with a number of limitations.
#' 
#' \itemize{
#'  \item{Street scores are overall very similar to scores from string matching
#'    but are interpeted differently. When tokenization is skipped, street scores
#'    represent the quality of character matching. When tokenization is performed,
#'    they represent the quality of word matching. In practice, this difference
#'    rarely matters.}
#'  \item{Tokens need to computed for all streets in a matched place. This is usually
#'    pretty fast, but could potentially become slower for larger queries or bigger
#'    places.}
#'  \item{When the place data consists of very few addresses, e.g., in small towns,
#'    IDF weights can be very noisy. In this case, tokenization can become random
#'    and potentially harmful.}
#' }
#'
#' @examples
#' \dontrun{
#' data(commaddr, package = "bkggeocoder2")
#'
#' gc <- bkg_geocode_offline(commaddr, cols = 2:5, place_match_quality = 0.7)
#' }
#'
#' @encoding UTF-8
#' @md
#'
#' @export
bkg_geocode_offline <- function(
    .data,
    cols = 1:4,
    db_path = bkg_db_path(),
    join_with_original = TRUE,
    crs = 3035,
    identifiers = "rs",
    place_match_quality = 0.8,
    hierarchical_weight = 0.5,
    house_number_penalty = 0.1,
    house_number_decay = 0.02,
    tokenize = FALSE,
    search = bkg_search("auto"),
    verbose = TRUE
) {
  args <- as.list(environment())
  args$.data <- NULL

  check_object(.data, "data.frame")
  check_vector(cols, c("character", "numeric"), size = seq(2, 4))
  cols <- get_data_columns(.data, cols)
  ac <- address_cols(cols)

  check_database(db_path)
  check_range(place_match_quality, min = 0, max = 1)
  check_range(hierarchical_weight, min = 0)
  check_range(house_number_penalty, min = 0, max = 1)
  check_range(house_number_decay, min = 0, max = 1)
  check_lgl(tokenize)
  check_lgl(verbose)
  check_lgl(join_with_original)
  plan <- bkg_search(search)
  
  cli(type = "line")
  cli(c(
    "i" = "Number of distinct addresses: {.val {nrow(.data)}}",
    "i" = "Targeted quality of place-matching: {.val {place_match_quality}}",
    "i" = "Place weight exponent: {.val {hierarchical_weight}}"
  ))
  cli("Subsetting data", type = "h2")
  
  .data <- cbind(data.frame(.iid = as.numeric(row.names(.data))), .data)

  # Fill missing columns
  for (k in c("zip", "place")) {
    if (is.null(ac[[k]])) {
      nm <- paste0(".", k, "_none")
      .data[[nm]] <- NA_character_
      ac[[k]] <- nm
      cols <- c(cols, nm)
    }
  }

  # Matching ----
  con <- suppressMessages(DBI::dbConnect(duckdb::duckdb()))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  
  place_step <- function(d, tr) {
    bkg_match_places_ddb(
      d,
      ac = ac,
      db_path = db_path,
      place_match_quality = place_match_quality,
      block = list(place = tr$place, zip = tr$zip),
      zip_only = tr$zip_only,
      con = con,
      verbose = verbose
    )
  }
  addr_step <- function(d, full) {
    bkg_match_addresses_ddb(
      d,
      ac = ac,
      db_path = db_path,
      hierarchical_weight = hierarchical_weight,
      house_number_penalty = house_number_penalty,
      hn_num_decay = house_number_decay,
      full_places = full,
      tokenize = tokenize,
      con = con,
      verbose = verbose
    )
  }
  
  # If zip code or place are missing, don't handle them.
  # TODO: it might be better if the `cols` argument is reworked
  # to enable zip and place to be left out of the data
  has_zip <- !is_blank(.data[[ac$zip]])
  has_place <- !is_blank(.data[[ac$place]])
  
  m <- bkg_run_tiers(
    .data[c(".iid", cols)],
    plan = plan,
    has_zip = has_zip,
    has_place = has_place,
    place_step = place_step,
    addr_step = addr_step,
    verbose = verbose
  )
  unmatched_ids <- m$todo$.iid
  unmatched_places <- unique(
    .data[.data$.iid %in% unmatched_ids, c(ac$zip, ac$place)]
  )
  
  # Data Cleaning ----
  unmatched <- unmatched_match(.data, ac, unmatched_ids, m$keys)
  cleaned_data <- bkg_clean_matched_addresses(
    rbind(m$geo, unmatched),
    identifiers = identifiers,
    verbose = verbose
  )
  cleaned_data$address_cleaned[cleaned_data$.iid %in% unmatched_ids] <- NA
  
  cleaned_data$match_tier <- m$tiers$tier[match(cleaned_data$.iid, m$tiers$.iid)]
  cleaned_data$fail_reason <- fail_reason(
    cleaned_data,
    unmatched_ids,
    no_info = .data$.iid[!has_zip & !has_place]
  )
  cleaned_data <- move_column(cleaned_data, "match_tier", before = "source")
  cleaned_data <- move_column(cleaned_data, "fail_reason", before = "source")
  
  if (isTRUE(join_with_original)) {
    # suffixes handles the rare case of a user column colliding with an
    # internal output name (e.g. a column literally called "score").
    cleaned_data <- merge(
      .data,
      cleaned_data,
      by = ".iid",
      all.x = TRUE,
      sort = TRUE,
      suffixes = c("", "_input")
    )
    
    cleaned_data <- sf::st_as_sf(tibble::as_tibble(cleaned_data))
  }
  
  # Remove internal id
  cleaned_data$.iid <- NULL
  
  cleaned_data <- sf::st_transform(cleaned_data, crs = crs)
  
  # Create Output ----
  structure(
    cleaned_data,
    unmatched_places = unmatched_places,
    call = match.call(),
    type = "offline",
    args = args,
    class = c("GeocodingResults2", class(cleaned_data))
  )
}


# Runs the search plan tier by tier. Rows that are not geocoded in a tier
# stay on the to-do list for the next one.
# Returns the combined matches (`geo`), the successful tier per row
# (`tiers`), the cleaned zip and place keys (`keys`) and the remaining rows
# (`todo`).
bkg_run_tiers <- function(
  todo,
  plan,
  has_zip,
  has_place,
  place_step,
  addr_step,
  verbose
) {
  all_ids <- todo$.iid
  geo <- list()
  tiers <- list()
  keys <- list()
  
  for (tr in plan) {
    if (!nrow(todo)) break
    if (length(geo) > 0) {
      cli("Retrying {nrow(todo)} row{?s} (tier: {tr$name})", type = "h2")
    }
    
    # A row is eligible if it has a zip code and/or place name, as far as
    # the tier needs them. If nothing is eligible, skip this tier.
    i <- match(todo$.iid, all_ids)
    elig <- if (tr$zip_only) {
      has_zip[i]
    } else {
      has_place[i] & (is.na(tr$zip) | has_zip[i])
    }
    if (!any(elig)) next
    
    places <- place_step(todo[elig, ], tr)
    ok <- places$place_matched_flag
    keys[[length(keys) + 1]] <-
      places[c(".iid", "place_match_key", "zip_match_key")]
    todo <- todo[!todo$.iid %in% places$.iid[ok], ]
    if (!any(ok)) next
    
    cli("Geocoding input data", type = "h2")
    res <- bkg_match_tier(places[ok, ], tr, addr_step)
    geo[[length(geo) + 1]] <- res$geo
    tiers[[length(tiers) + 1]] <- res$tiers
  }
  
  list(
    geo = if (length(geo)) {
      do.call(rbind, geo)
    } else {
      addr_step(data.frame(.iid = numeric(0)), FALSE)
    },
    tiers = bind_or(tiers, data.frame(.iid = numeric(0), tier = character(0))),
    keys = bind_or(keys, data.frame(
      .iid = numeric(0),
      place_match_key = character(0),
      zip_match_key = character(0)
    )),
    todo = todo
  )
}


# Address matching for the place-matched rows of one tier.
bkg_match_tier <- function(matched, tr, addr_step) {
  g <- addr_step(matched, tr$street_search == "place")
  tier <- rep(tr$name, nrow(g))
  
  # Street not found in the matched zip: retry within the entire place
  miss <- is.na(g$RS)
  if (tr$street_search == "zip_then_place" && any(miss)) {
    g2 <- addr_step(matched[matched$.iid %in% g$.iid[miss], ], TRUE)
    g <- rbind(g[!miss, ], g2)
    tier <- c(tier[!miss], rep("place", nrow(g2)))
  }

  list(
    geo = g,
    tiers = data.frame(.iid = g$.iid, tier = ifelse(is.na(g$RS), NA_character_, tier))
  )
}


bind_or <- function(lst, empty) {
  if (length(lst)) do.call(rbind, lst) else empty
}


fail_reason <- function(cleaned, unmatched_ids, no_info) {
  ifelse(
    cleaned$.iid %in% unmatched_ids,
    ifelse(
      cleaned$.iid %in% no_info,
      "no zip code or place given",
      "place not matched"
    ),
    ifelse(is.na(cleaned$rs), "street not matched", NA_character_)
  )
}


match_col <- function(.data, i) {
  if (is.character(i)) match(i, names(.data)) else i
}


get_data_columns <- function(.data, cols) {
  in_df <- cols %in% colnames(.data) | between(cols, 1, ncol(.data))
  if (!all(in_df)) {
    cli::cli_abort(
      "The following columns in `cols` are not present in `.data`: {.val {cols[!in_df]}}",
      "i" = "Make sure all `cols` exist in the input data."
    )
  }

  data_cols <- names(.data[cols])
  names(data_cols) <- names(cols)
  data_cols
}


#' Resolve the column roles of the `cols` argument
#'
#' @param cols Length 3 (street+house number, zip, place) or 4 (street,
#' house number, zip, place) character vector of column names.
#'
#' @returns List with `street`, `hn` (NULL if not given separately), `zip`
#' and `place`.
#'
#' @noRd
address_cols <- function(cols) {
  cols <- as.list(cols)
  n <- length(cols)
  nm <- names(cols)

  if (n == 2) {
    req <- c("street", "house_number", "zip", "place")
    if (!has_names(cols, req)) {
      cli::cli_abort(paste(
        "If only two columns are passed, you need to specify, what they refer to,",
        "e.g. `cols = c(street = 1, place = 2)`."
      ))
    }

    list(
      street = cols[["street"]],
      hn = cols[["house_number"]],
      zip = cols[["zip"]],
      place = cols[["place"]]
    )
  } else if (n == 3 && "house_number" %in% nm) {
    if (!any(c("zip", "place") %in% nm)) {
      cli::cli_abort(paste(
        "If `house_number` is passed with three columns, name the third one",
        "`zip` or `place`."
      ))
    }

    list(
      street = cols[["street"]] %||% cols[[1]],
      hn = cols[["house_number"]],
      zip = cols[["zip"]],
      place = cols[["place"]]
    )
  } else {
    list(
      street = cols[["street"]] %||% cols[[1]],
      hn = if (n == 4) cols[["house_number"]] %||% cols[[2]],
      zip = cols[["zip"]] %||% cols[[n - 1]],
      place = cols[["place"]] %||% cols[[n]]
    )
  }
}
