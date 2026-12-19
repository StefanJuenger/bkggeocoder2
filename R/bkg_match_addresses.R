#' Match addresses against the local BKG database (DuckDB)
#'
#' Reads Parquet partitions directly via DuckDB -- only for the relevant
#' places. Uses two-stage matching: first best street, then best house
#' number within that street. String normalization uses German-specific
#' transliteration + \code{strip_accents()} in SQL.
#'
#' @param matched_data Data frame of place-matched addresses.
#' @param ac Address column roles, see `address_cols()`.
#' @param db_path Path to the local Parquet database.
#' @param hierarchical_weight Exponent for score dampening.
#' @param house_number_penalty Penalty subtracted from the house-number
#' score if the input and matched house number differ.
#' @param hn_num_decay Score lost per unit of numeric house number distance.
#' The house number score is the larger of the Jaro-Winkler similarity and
#' `1 - hn_num_decay * abs(difference)`.
#' @param con A DuckDB connection object.
#' @param verbose Whether to print progress.
#'
#' @noRd
bkg_match_addresses_ddb <- function(
  matched_data,
  ac,
  db_path,
  hierarchical_weight = 0.5,
  house_number_penalty = 0.1,
  hn_num_decay = 0.1,
  full_places = FALSE,
  con,
  verbose = TRUE
) {
  has_hn <- !is.null(ac$hn)

  # If place matching failed, return an empty dataframe.
  if (!nrow(matched_data)) {
    return(empty_match(has_hn))
  }

  cli(
    msg = "Preparing data for address matching...",
    msg_done = "Prepared data for address matching.",
    msg_failed = "Could not prepare data for address matching.",
    type = "progress_step"
  )

  inp <- prepare_address_input(matched_data, ac)

  cli(
    msg = "Matching addresses via DuckDB...",
    msg_done = "Address matching finished.",
    msg_failed = "Address matching failed.",
    type = "progress_step"
  )

  geocoded <- query_addresses(con, inp, db_path, full_places, hn_num_decay)

  cli(type = "progress_done")

  geocoded <- score_matches(geocoded, inp, has_hn, hierarchical_weight, house_number_penalty)

  # Keep all input rows, even those dropped by the inner joins
  result <- merge(
    unique(inp[".iid"]),
    geocoded[c(".iid", result_cols(has_hn))],
    by = ".iid",
    all.x = TRUE
  )

  i <- match(result$.iid, inp$.iid)
  for (col in grep("_(input|cleaned)$", names(result), value = TRUE)) {
    na <- is.na(result[[col]])
    result[[col]][na] <- as.character(inp[[col]][i][na])
  }

  report_matches(result, inp, verbose = verbose)
  result
}


# Runs the two-stage address matching in DuckDB.
query_addresses <- function(con, inp, db_path, full_places, hn_num_decay) {
  # Only read the parquet files of the relevant places
  paths <- bkg_ga_parquet_glob(db_path, unique(inp$place_slug))

  with_duckdb_table(con, inp, "input_addr_", function(input_tbl) {
    sql <- glue::glue(
      read_file(pkg_file("address_match.sql")),
      street = nk_street("street"),
      hn = nk("house_number_full"),
      pq_path = paste(DBI::dbQuoteString(con, paths), collapse = ", "),
      street_clean = nk_street("street_cleaned"),
      hn_clean = nk("COALESCE(house_number_cleaned, '')"),
      input_tbl = input_tbl,
      full_places = as.character(isTRUE(full_places)),
      hn_num_decay = format(hn_num_decay, scientific = FALSE),
      .open = "__",
      .close = "__"
    )
    tryCatch(
      DBI::dbGetQuery(con, sql),
      error = function(e) {
        cli::cli_abort(c(
          "DuckDB address matching failed.",
          "x" = conditionMessage(e)
        ))
      }
    )
  })
}


# One row per place-matched input row, with fixed internal column names.
prepare_address_input <- function(d, ac) {
  street <- trimws(d[[ac$street]])

  # Split street and house number if provided as one string
  if (is.null(ac$hn)) {
    sp <- split_street_house(street)
    street_key <- sp$street
    hn <- sp$house
    whole <- street
  } else {
    street_key <- street
    hn <- as.character(d[[ac$hn]])
    whole <- paste_na(street, hn)
  }

  # Fix Mannheim square addresses specifically
  street_key <- gsub("^([A-Z])([1-9])$", "\\1 \\2", street_key)

  data.frame(
    .iid = d$.iid,
    place_slug = d$place_slug,
    zip_code_matched = d$zip_code_matched,
    place_score = d$total_score,
    whole_address_input = whole,
    street_input = street,
    street_cleaned = apply_input_fixes(street_key, "street"),
    house_number_input = hn,
    house_number_cleaned = apply_input_fixes(hn, "house_number"),
    zip_code_input = as.character(d[[ac$zip]]),
    zip_code_cleaned = d$zip_match_key,
    place_input = as.character(d[[ac$place]]),
    place_cleaned = d$place_match_key,
    check.names = FALSE
  )
}


#' Adds the place score, penalizes house number mismatches and computes the
#' hierarchical total score.
#' 
#' @param geocoded Geocoding output
#' @param inp Geocoding input
#' @param has_hn Whether a house number was provided separately
#' @param hierarchical_weight Score weight
#' @param house_number_penality Penality if house numbers do not match
#' 
#' @noRd
score_matches <- function(
  geocoded,
  inp,
  has_hn,
  hierarchical_weight,
  house_number_penalty
) {
  i <- match(geocoded$.iid, inp$.iid)
  geocoded$place_score <- inp$place_score[i]
  geocoded$zip_code_cleaned <- inp$zip_code_cleaned[i]
  geocoded$place_cleaned <- inp$place_cleaned[i]

  # Penalty only if house numbers differ and the numeric distance (decay)
  # has not already scored the mismatch.
  mismatch <- geocoded$house_number_cleaned != geocoded$house_number_output
  mismatch[is.na(mismatch)] <- FALSE
  mismatch <- mismatch & !(geocoded$hn_diff > 0 & !is.na(geocoded$hn_diff))
  hs <- geocoded$house_number_score
  hs[mismatch] <- hs[mismatch] - house_number_penalty
  hs[hs < 0] <- 0

  # No house number given or detected: the score is not applicable.
  if (!has_hn) {
    hs[is.na(geocoded$house_number_input)] <- NA_real_
  }
  geocoded$house_number_score <- hs

  hn_part <- pmax(hs, 0.5) ^ hierarchical_weight
  hn_part[is.na(hn_part)] <- 1
  geocoded$score <-
    pmax(geocoded$place_score, 0.5) ^ hierarchical_weight *
    pmax(geocoded$street_score, 0.5) ^ hierarchical_weight *
    hn_part

  geocoded
}


report_matches <- function(result, inp, verbose = TRUE) {
  n_geocoded <- sum(!is.na(result$RS))
  n_in <- nrow(inp)
  if (!n_geocoded) {
    cli("No address could be geocoded. Check your input!", type = "warn")
  } else if (n_geocoded == length(unique(inp$.iid))) {
    cli("All place-matched addresses could be geocoded.", type = "success")
  } else {
    cli("{.val {n_geocoded}} out of {.val {n_in}} place-matched address{?es} could be geocoded.")
  }
}


# Names of the address component columns of the match result.
component_cols <- function(has_hn) {
  parts <- c("street", if (has_hn) "house_number", "zip_code", "place")
  c(
    "whole_address_input",
    "whole_address_output",
    paste0(rep(parts, each = 3), c("_input", "_output", "_cleaned"))
  )
}


result_cols <- function(has_hn) {
  c(
    "score", "place_score", "street_score", "house_number_score",
    "whole_address_add", "RS", "x", "y", component_cols(has_hn)
  )
}


# Rows for inputs without a place match: input values only, NA otherwise.
unmatched_match <- function(.data, ac, ids, keys) {
  has_hn <- !is.null(ac$hn)
  out <- empty_match(has_hn)[rep(NA_integer_, length(ids)), ]
  rownames(out) <- NULL
  out$.iid <- ids

  raw <- .data[match(ids, .data$.iid), ]
  chr <- function(v) as.character(trimws(v))
  st <- chr(raw[[ac$street]])
  hn <- if (has_hn) chr(raw[[ac$hn]])
  k <- match(ids, keys$.iid)
  out$whole_address_input <- paste_na(st, hn)
  out$street_input <- st
  out$zip_code_input <- chr(raw[[ac$zip]])
  out$place_input <- chr(raw[[ac$place]])
  out$zip_code_cleaned <- keys$zip_match_key[k]
  out$place_cleaned <- keys$place_match_key[k]
  if (has_hn) out$house_number_input <- hn
  out
}


empty_match <- function(has_hn) {
  num <- c(".iid", "score", "place_score", "street_score", "house_number_score", "x", "y")
  chr <- c("whole_address_add", "RS", component_cols(has_hn))
  cols <- c(
    rep(list(numeric(0)), length(num)),
    rep(list(character(0)), length(chr))
  )
  data.frame(setNames(cols, c(num, chr)), check.names = FALSE)
}
