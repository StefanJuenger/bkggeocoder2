#' Match data's places and zip codes against the local database
#' 
#' @param .data Address data.
#' @param ac Address column roles, see `address_cols()`.
#' @param db_path Path to the database containing the place data.
#' @param place_match_quality Desired minimum quality of place matching.
#' @param block Named list of keys by which to block place matching.
#' @param zip_only Whether to base place matching only on zip codes.
#' @param con A database connection.
#' @param verbose Whether to show messages.
#'
#' @noRd
bkg_match_places_ddb <- function(
    .data,
    ac,
    db_path,
    place_match_quality = 0.85,
    block = list(place = NA, zip = 3),
    zip_only = FALSE,
    con,
    verbose
) {
  
  place <- ac$place
  zip_code <- ac$zip

  # Unwrap block statements by name, position, or existence
  place_block_spec <- unlist(block["place"]) %|||% unlist(block[1]) %|||% NA
  zip_block_spec <- unlist(block["zip"]) %|||% unlist(block[2]) %|||% NA

  # Create block statements for SQL
  place_block <- if (is.na(place_block_spec)) {
    "place_simple"
  } else {
    sprintf("substr(place_simple, 1, %s)", place_block_spec)
  }
  zip_block <- if (is.na(zip_block_spec)) {
    "zip_code"
  } else {
    sprintf("substr(zip_code, 1, %s)", zip_block_spec)
  }

  # Vary join specification depending on whether database should block on
  # zip, place, or both
  join_spec <- paste(
    "ON",
    paste(c(
      if (!is.na(zip_block_spec)) "input.zip_block = ref.zip_block",
      if (!is.na(place_block_spec)) "input.place_block = ref.place_block"
    ), collapse = " AND ")
  )
  
  # Turn blank values to NA_character_
  .data <- blank_to_na(.data, cols = c(zip_code, place))

  # Fix 4-digit zip codes
  .data[[zip_code]] <- fix_plz(.data[[zip_code]])
  
  # Apply input fixes
  .data$place_match_key <- apply_input_fixes_safely(.data[[place]], "place")
  .data$zip_match_key <- apply_input_fixes_safely(.data[[zip_code]], "zip_code")
  
  cli("Found {.val {nrow(unique(.data[c(place, zip_code)]))}} distinct places.")
  cli("Matching places via DuckDB...", type = "step")
  
  zip_places_path <- file.path(db_path, "zip_places", "ga_zip_places.parquet")
  
  # Zip-only matching ignores the place name. A zip code shared by several
  # places keeps one candidate row per place, the street decides later.
  part_by <- if (zip_only) "\".iid\", place_slug" else "\".iid\""
  
  # Place-only tiers do not score the zip code
  ignore_zip <- as.character(isTRUE(is.na(zip_block_spec) && !zip_only))

  matched <- with_duckdb_table(con, .data, "input_places_", function(input_tbl) {
    sql <- glue::glue(
      read_file(pkg_file("place_match.sql")),
      place_simple = nk_plain("concat(place, ' ', COALESCE(place_add, ''))"),
      place_bare = nk_plain("place"),
      places_path = DBI::dbQuoteString(con, zip_places_path),
      place_block = place_block,
      zip_block = zip_block,
      place_match_key = nk_plain("place_match_key"),
      input_tbl = input_tbl,
      ignore_zip = ignore_zip,
      join_spec = join_spec,
      part_by = part_by,
      .open = "__",
      .close = "__"
    )
    DBI::dbGetQuery(con, sql)
  })
  
  # Merge back
  result <- merge(
    .data,
    matched[, c(
      ".iid", "place_matched", "zip_code_matched",
      "place_slug", "total_score"
    )],
    by = ".iid",
    all.x = TRUE
  )
  
  # Determine if a match can be classified a match
  result$place_matched_flag <- if (zip_only) {
    !is.na(result$total_score)
  } else {
    !is.na(result$total_score) & result$total_score >= place_match_quality
  }
  
  # Split unmatched output from matched output
  unmatched <- result[!result$place_matched_flag, c(zip_code, place)]
  unmatched <- unmatched[!duplicated(unmatched), ]
  
  n_matched <- length(unique(result$.iid[result$place_matched_flag]))
  cli(type = "progress_done")
  cli("{.val {n_matched}} / {.val {nrow(.data)}} places matched.")
  
  structure(result, unmatched_places = unmatched)
}


# apply_input_fixes() on the non-missing values only.
apply_input_fixes_safely <- function(x, component) {
  ok <- !is.na(x)
  if (any(ok)) x[ok] <- apply_input_fixes(x[ok], component)
  x
}


#' Turns blank to missing values in a dataframe
#' @noRd
blank_to_na <- function(.data, cols = NULL) {
  cols <- cols %||% colnames(.data)
  for (col in cols) {
    v <- trimws(as.character(.data[[col]]))
    v[is_blank(v)] <- NA_character_
    .data[[col]] <- v
  }

  .data
}


#' Appends leading zero to 4-digit zip codes
#' @noRd
fix_plz <- function(zip) {
  short <- !is.na(zip) & nchar(zip) == 4
  zip[short] <- paste0("0", zip[short])
  zip
}