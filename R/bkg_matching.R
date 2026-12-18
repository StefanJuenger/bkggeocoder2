# Internal matching steps used by bkg_geocode_offline() (see
# bkg_geocode_offline.R): place matching -> address matching -> result
# cleaning. None of these functions are meant to be called independently.

# Shared SQL string normalization helpers ----
# Normalized inside DuckDB SQL rather than in R, so reference (Parquet)
# and input data always go through the exact same logic.

# German-specific transliteration (mirrors the historical dyn_comparator()
# approach): umlaut expansion + accent stripping + lowercasing. No
# non-alphanumeric stripping yet -- see nk_plain()/nk_street() for that.
nk <- function(expr) {
  sprintf(
    paste0(
      "lower(strip_accents(",
      "replace(replace(replace(replace(replace(replace(replace(",
      "%s, '\u00e4','ae'), '\u00f6','oe'), '\u00fc','ue'), '\u00df','ss'), '\u00c4','Ae'), '\u00d6','Oe'), '\u00dc','Ue')",
      "))"
    ),
    expr
  )
}

# nk() + stripping all non-alphanumeric characters. Used wherever two
# strings should be compared as plain normalized keys (place names, house
# numbers) without any further domain-specific reduction.
nk_plain <- function(expr) {
  sprintf("regexp_replace(%s, '[^a-z0-9]', '', 'g')", nk(expr))
}

# Street normalization:
#   1. nk() handles umlauts+accents+lower ("strasse/stra\u00dfe" spellings)
#   2. Reduce strasse/weg at WORD BOUNDARIES (\b)
#   3. Strip all non-alphanumeric chars
nk_street <- function(expr) {
  reduced <- sprintf(
    "regexp_replace(regexp_replace(%s, 'strasse\\b', 'x', 'g'), 'weg\\b', 'y', 'g')",
    nk(expr)
  )
  sprintf("regexp_replace(%s, '[^a-z0-9]', '', 'g')", reduced)
}

# Missing-value helpers ----

# NA or blank strings both count as missing.
is_blank <- function(x) {
  is.na(x) | !nzchar(trimws(as.character(x)))
}

# paste() that skips missing parts instead of printing "NA".
paste_na <- function(...) {
  parts <- Filter(Negate(is.null), list(...))
  parts <- lapply(parts, function(v) {
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  })
  out <- do.call(paste, parts)
  trimws(gsub(" {2,}", " ", out))
}

# apply_input_fixes() on the non-missing values only.
fix_na <- function(x, component) {
  ok <- !is.na(x)
  if (any(ok)) x[ok] <- apply_input_fixes(x[ok], component)
  x
}

# Step 1: place matching (DuckDB) ----

#' Match data's places and zip codes against the local database (DuckDB)
#'
#' @noRd
bkg_match_places_ddb <- function(
    .data,
    cols,
    db_path,
    place_match_quality = 0.85,
    block = list(place = NA, zip = 3),
    zip_only = FALSE,
    con,
    verbose
) {
  
  place <- ifelse(length(cols) == 4, cols[4], cols[3])
  zip_code <- ifelse(length(cols) == 4, cols[3], cols[2])
  place_block_spec <- unlist(block["place"]) %|||% unlist(block[1]) %|||% NA
  zip_block_spec = unlist(block["zip"]) %|||% unlist(block[2]) %|||% NA
  place_block <- ifelse(
    is.na(place_block_spec),
    "place_simple",
    sprintf("substr(place_simple, 1, %s)", place_block_spec)
  )
  zip_block <- ifelse(
    is.na(zip_block_spec),
    "zip_code",
    sprintf("substr(zip_code, 1, %s)", zip_block_spec)
  )
  join_spec <- paste(
    "ON",
    paste(c(
      if (!is.na(zip_block_spec)) "input.zip_block = ref.zip_block",
      if (!is.na(place_block_spec)) "input.place_block = ref.place_block"
    ), collapse = " AND ")
  )
  
  # Prepare input ----
  
  # Blank values become NA. Columns are forced to character so that an
  # all-missing column still has a usable type in DuckDB.
  for (col in c(zip_code, place)) {
    v <- trimws(as.character(.data[[col]]))
    v[is_blank(v)] <- NA_character_
    .data[[col]] <- v
  }
  .data[[zip_code]] <- vapply(.data[[zip_code]], function(zip) {
    if (!is.na(zip) && nchar(zip) == 4) paste0("0", zip) else zip
  }, FUN.VALUE = character(1))
  
  # Matching-key only, applied locally (like Mannheim in
  # bkg_match_addresses_ddb) -- fixes never touch the displayed columns.
  .data$place_match_key <- fix_na(.data[[place]], "place")
  
  # Computed AFTER the leading-zero padding above, so a registered fix
  # can't accidentally skip it.
  .data$zip_match_key <- fix_na(.data[[zip_code]], "zip_code")
  
  if (isTRUE(verbose)) {
    n_places <- nrow(unique(.data[c(
      if (!is.na(place_block_spec)) place,
      if (!is.na(zip_block_spec)) zip_code
    )]))
    cli::cli_inform(
      "Found {.val {nrow(unique(.data[c(place, zip_code)]))}} distinct places."
    )
    cli::cli_progress_step("Matching places via DuckDB...")
  }
  
  # Register input, reference lookup table lazily ----
  # The ZIP/place lookup table is never pulled into R -- referenced
  # directly via read_parquet() and normalized in SQL, so both sides of
  # the comparison go through the same logic (see nk_plain()).
  
  zip_places_path <- file.path(db_path, "zip_places", "ga_zip_places.parquet")
  
  input_tbl <- paste0("input_places_", sample.int(1e6, 1))
  duckdb::duckdb_register(con, input_tbl, .data)
  on.exit(
    DBI::dbExecute(con, sprintf("DROP VIEW IF EXISTS %s", input_tbl)),
    add = TRUE
  )
  
  # Zip-only matching ignores the place name. A zip code shared by several
  # places keeps one candidate row per place, the street decides later.
  zip_filter <- ""
  part_by <- if (zip_only) "\".iid\", place_slug" else "\".iid\""
  
  # Place-only tiers do not score the zip code
  ignore_zip <- if (is.na(zip_block_spec) && !zip_only) "TRUE" else "FALSE"
  
  # SQL matching (reclin2-like scoring) ----
  # Zip codes are blocked on their first 3 digits rather than joined on
  # exact equality, so a single-digit typo doesn't produce zero
  # candidates. Blocking keeps the candidate set small (still trivial for
  # jaro_winkler_similarity) while scoring the exact zip fuzzily
  # alongside the place name instead of using it as a hard filter.
  sql <- sprintf("
    WITH ref_norm AS (
      SELECT
        place,
        place_add,
        zip_code,
        place_slug,
        trim(concat(place, ' ', COALESCE(place_add, ''))) AS place_full,
        %s AS place_simple,
        %s AS place_bare,
        zip_code AS zip_code
      FROM read_parquet(%s)
      %s
    ),
    ref AS (
      SELECT
        *,
        %s AS place_block,
        %s AS zip_block
      FROM ref_norm
    ),
    input_norm AS (
      SELECT
        *,
        %s AS place_simple,
        zip_match_key AS zip_code
      FROM %s
    ),
    input AS (
      SELECT
        *,
        %s AS place_block,
        %s AS zip_block
      FROM input_norm
    ),
    scored AS (
      SELECT
        input.*,
        ref.place_full AS place_matched,
        ref.zip_code AS zip_code_matched,
        ref.place_slug,
        -- Ort similarity: both sides normalized identically via nk_plain().
        -- A missing input value is neutral (1.0) so that the other
        -- component decides; rows without any candidate stay NULL.
        CASE
          WHEN ref.place_slug IS NULL THEN NULL
          WHEN input.place_simple IS NULL OR input.place_simple = '' THEN 1.0
          ELSE GREATEST(
            jaro_winkler_similarity(input.place_simple, ref.place_simple),
            jaro_winkler_similarity(input.place_simple, ref.place_bare)
          )
        END AS place_score,
        -- PLZ similarity: fuzzy, not exact, so a single-digit typo is
        -- penalized rather than filtered out. Uses zip_match_key (post
        -- input fixes), not the raw column.
        CASE
          WHEN ref.place_slug IS NULL THEN NULL
          WHEN %s THEN 1.0
          WHEN input.zip_match_key IS NULL OR input.zip_match_key = '' THEN 1.0
          ELSE jaro_winkler_similarity(input.zip_match_key, ref.zip_code)
        END AS zip_score,
        -- kombinierter Score (multiplikativ stabiler)
        (place_score * zip_score) AS total_score
      FROM input
      LEFT JOIN ref
        %s
    )
    SELECT *
    FROM scored
      QUALIFY ROW_NUMBER() OVER (
        PARTITION BY %s
        ORDER BY
          -- An exact zip match (zip_score = 1.0) with a plausible place
          -- score (>= 0.6) always wins over a fuzzy-zip candidate,
          -- regardless of total_score: same-block zip codes alone already
          -- score ~0.8-0.92 via jaro_winkler, too close to 1.0 to reliably
          -- protect a correct-but-imperfect place match otherwise. Fuzzy
          -- candidates only compete when no exact-zip candidate clears
          -- this bar (i.e. an actual zip-code typo).
          (zip_score >= 0.999 AND place_score >= 0.6) DESC,
          total_score DESC,
          place_matched
      ) = 1",
    nk_plain("concat(place, ' ', COALESCE(place_add, ''))"),
    nk_plain("place"),
    DBI::dbQuoteString(con, zip_places_path),
    zip_filter,
    place_block,
    zip_block,
    nk_plain("place_match_key"),
    input_tbl,
    place_block,
    zip_block,
    ignore_zip,
    join_spec,
    part_by
  )

  matched <- DBI::dbGetQuery(con, sql)
  
  # Merge back ----
  result <- merge(
    .data,
    matched[, c(".iid", "place_matched", "zip_code_matched",
                "place_slug", "total_score")],
    by = ".iid",
    all.x = TRUE
  )
  
  result$place_matched_flag <- if (zip_only) {
    !is.na(result$total_score)
  } else {
    !is.na(result$total_score) & result$total_score >= place_match_quality
  }
  
  unmatched <- result[!result$place_matched_flag,
                      c(zip_code, place)]
  unmatched <- unmatched[!duplicated(unmatched), ]
  
  if (isTRUE(verbose)) {
    cli::cli_progress_done()
    
    n_matched <- length(unique(result$.iid[result$place_matched_flag]))
    
    cli::cli_inform(
      "{.val {n_matched}} / {.val {nrow(.data)}} places matched."
    )
  }
  
  structure(result, unmatched_places = unmatched)
}


# Step 2: address matching (DuckDB) ----

#' Match addresses against the local BKG database (DuckDB)
#'
#' Reads Parquet partitions directly via DuckDB -- only for the relevant
#' places. Uses two-stage matching: first best street, then best house
#' number within that street. String normalization uses German-specific
#' transliteration + \code{strip_accents()} in SQL.
#'
#' @param matched_data Data frame of place-matched addresses.
#' @param cols Column names for address components.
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
    cols,
    db_path,
    hierarchical_weight = 0.5,
    house_number_penalty = .05,
    hn_num_decay = .1,
    full_places = FALSE,
    con,
    verbose
) {
  street <- cols[1]
  house_number <- ifelse(length(cols) == 4, cols[2], "")
  zip_code <- ifelse(length(cols) == 4, cols[3], cols[2])
  place <- ifelse(length(cols) == 4, cols[4], cols[3])

  # Nothing to match (e.g. every address failed place-matching) -- bail
  # out before an empty parquet-path list produces invalid SQL, and
  # paste0() silently misbehaves on zero-row input.
  if (!nrow(matched_data)) {
    empty <- data.frame(
      .iid = matched_data$.iid,
      score = numeric(0),
      place_score = numeric(0),
      street_score = numeric(0),
      house_number_score = numeric(0),
      whole_address.x = character(0),
      whole_address.y = character(0),
      whole_address_add = character(0),
      RS = character(0),
      x = character(0),
      y = character(0),
      check.names = FALSE
    )
    empty[[paste0(street, ".x")]] <- character(0)
    empty[[paste0(street, ".y")]] <- character(0)
    empty[[paste0(street, ".cleaned")]] <- character(0)
    if (house_number != "") {
      empty[[paste0(house_number, ".x")]] <- character(0)
      empty[[paste0(house_number, ".y")]] <- character(0)
      empty[[paste0(house_number, ".cleaned")]] <- character(0)
    }
    empty[[paste0(zip_code, ".x")]] <- character(0)
    empty[[paste0(zip_code, ".y")]] <- character(0)
    empty[[paste0(zip_code, ".cleaned")]] <- character(0)
    empty[[paste0(place, ".x")]] <- character(0)
    empty[[paste0(place, ".y")]] <- character(0)
    empty[[paste0(place, ".cleaned")]] <- character(0)
    
    return(empty)
  }
  
  if (isTRUE(verbose)) {
    cli::cli_progress_step(
      msg = "Preparing data for address matching...",
      msg_done = "Prepared data for address matching.",
      msg_failed = "Could not prepare data for address matching."
    )
  }
  
  # Prepare input data in R ----
  # Preserve the raw street text for display -- whole_address_in (which
  # feeds address_input) is built from THIS, below, never from the
  # cleaned matching key.
  matched_data$street_raw <- trimws(matched_data[[street]])
  
  # Fix Mannheim square addresses (matching-key only), then apply
  # registered input fixes locally -- mirrors the zip_code/place fixes
  # in bkg_match_places_ddb().
  # Street and house number in one column: split them so the house number
  # is scored on its own instead of drowning in the street string.
  split_hn <- house_number == ""
  if (split_hn) {
    sp <- split_street_house(matched_data$street_raw)
    street_key <- sp$street
  } else {
    street_key <- matched_data$street_raw
  }
  street_for_matching <- gsub(
    "^([A-Z])([1-9])$", "\\1 \\2",
    street_key
  )
  matched_data$street_clean <- apply_input_fixes(street_for_matching, "street")
  
  # Whole address for DISPLAY -- built from the raw street text, never
  # from street_clean, so address_input always reflects exactly what was
  # entered, regardless of which input fixes are registered.
  matched_data$whole_address_in <- trimws(paste0(
    matched_data$street_raw,
    if (house_number %in% colnames(matched_data)) {
      paste0(" ", matched_data[[house_number]])
    }
  ))
  
  # House number as character, kept exactly as entered -- this is the
  # displayed value (house_number_input).
  if (house_number %in% colnames(matched_data)) {
    matched_data$hn_input <- as.character(matched_data[[house_number]])
  } else if (split_hn) {
    matched_data$hn_input <- sp$house
  } else {
    matched_data$hn_input <- NA_character_
  }
  
  # Matching-key only. Comparing the raw range string via jaro_winkler
  # can match an unrelated house number sharing characters with the
  # range (e.g. "13-15" vs "135"), hence collapse_house_number_range().
  matched_data$hn_input_key <- apply_input_fixes(matched_data$hn_input, "house_number")
  
  # Build parquet paths for relevant places only ----
  relevant_slugs <- unique(matched_data$place_slug)
  parquet_paths <- bkg_ga_parquet_glob(db_path, relevant_slugs)
  parquet_sql <- paste(DBI::dbQuoteString(con, parquet_paths), collapse = ", ")
  
  if (isTRUE(verbose)) {
    cli::cli_progress_step(
      msg = "Matching addresses via DuckDB...",
      msg_done = "Address matching finished.",
      msg_failed = "Address matching failed."
    )
  }
  
  # Register input data ----
  input_tbl <- paste0("input_addr_", sample.int(1e6, 1))
  duckdb::duckdb_register(con, input_tbl, matched_data)
  on.exit(
    DBI::dbExecute(con, sprintf("DROP VIEW IF EXISTS %s", input_tbl)),
    add = TRUE
  )

  # String normalization uses the shared nk()/nk_street() helpers defined at
  # the top of this file, so both matching steps stay consistent.
  # Two-stage SQL matching ----
  # house_number_full is already the canonical, combined house number
  # (computed once when the database was built, see combine_house_number()
  # in utils.R) -- no need to recombine house_number/house_number_add here.
  sql <- sprintf("
    WITH addr AS (
      SELECT
        *,
        %s AS street_norm,
        %s AS hn_norm
      FROM read_parquet([%s])
    ),
    input_norm AS (
      SELECT
        *,
        %s AS street_norm,
        %s AS hn_norm
      FROM %s
    ),
    street_match AS (
      SELECT
        input.\".iid\",
        input.street_raw,
        input.street_clean,
        input.hn_norm AS input_hn_norm,
        input.hn_input,
        input.hn_input_key,
        input.whole_address_in,
        input.\"%s\" AS zip_code_in,
        input.\"%s\" AS place_in,
        addr.street AS street_out,
        addr.zip_code AS zip_code_out,
        addr.place AS place_out,
        addr.place_slug,
        jaro_winkler_similarity(input.street_norm, addr.street_norm) AS street_score
      FROM input_norm input
      INNER JOIN addr
        ON input.place_slug = addr.place_slug
        %s
      QUALIFY ROW_NUMBER() OVER (
        PARTITION BY input.\".iid\"
        ORDER BY street_score DESC
      ) = 1
    ),
    hn_match AS (
      SELECT
        sm.\".iid\",
        sm.street_raw,
        sm.street_clean,
        sm.hn_input,
        sm.hn_input_key,
        sm.whole_address_in,
        sm.zip_code_in,
        sm.place_in,
        sm.street_score,
        addr2.street AS street_out,
        addr2.house_number_full AS hn_out,
        addr2.zip_code AS zip_code_out,
        addr2.place AS place_out,
        addr2.whole_address AS whole_address_out,
        addr2.whole_address_add,
        addr2.RS,
        addr2.x,
        addr2.y,
        abs(
          TRY_CAST(regexp_extract(sm.input_hn_norm, '[0-9]+', 0) AS INT) -
          TRY_CAST(regexp_extract(addr2.hn_norm, '[0-9]+', 0) AS INT)
        ) AS hn_diff,
        GREATEST(
          jaro_winkler_similarity(sm.input_hn_norm, addr2.hn_norm),
          CASE WHEN hn_diff > 0 THEN GREATEST(0, 1 - %s * hn_diff) ELSE 0 END
        ) AS house_number_score
      FROM street_match sm
      INNER JOIN addr addr2
        ON sm.place_slug = addr2.place_slug
        %s
        AND sm.street_out = addr2.street
      QUALIFY ROW_NUMBER() OVER (
        PARTITION BY sm.\".iid\"
        ORDER BY
          (sm.input_hn_norm = addr2.hn_norm) DESC,
          hn_diff ASC NULLS LAST,
          house_number_score DESC,
          TRY_CAST(regexp_extract(addr2.hn_norm, '[0-9]+', 0) AS INT) ASC NULLS LAST,
          (addr2.hn_norm = regexp_extract(addr2.hn_norm, '[0-9]+', 0)) DESC,
          addr2.hn_norm ASC,
          addr2.whole_address ASC
      ) = 1
    )
    SELECT * FROM hn_match
  ",
    nk_street("street"),
    nk("house_number_full"),
    parquet_sql,
    nk_street("street_clean"),
    nk("COALESCE(hn_input_key, '')"),
    input_tbl,
    zip_code, place,
    if (!full_places) "AND input.zip_code_matched = addr.zip_code" else "",
    format(hn_num_decay, scientific = FALSE),
    if (!full_places) "AND sm.zip_code_out = addr2.zip_code" else ""
  )

  geocoded <- tryCatch(
    DBI::dbGetQuery(con, sql),
    error = function(e) {
      cli::cli_abort(c(
        "DuckDB address matching failed.",
        "x" = conditionMessage(e)
      ))
    }
  )
  
  if (isTRUE(verbose)) {
    cli::cli_progress_done()
  }
  
  # Compute hierarchical score in R ----
  place_score <-
    matched_data$total_score[match(geocoded$.iid, matched_data$.iid)]
  geocoded$place_score <- place_score
  
  # Penalty for non-matching house numbers. hn_out is already the canonical
  # combination of house_number + house_number_add, computed once when the
  # database was built (see combine_house_number() in utils.R), and
  # hn_input_key is the range-collapsed matching key (see above) -- comparing
  # the raw hn_input here would flag every resolved range (e.g. "13-15" vs.
  # matched "13") as a mismatch.
  mismatch <- geocoded$hn_input_key != geocoded$hn_out
  mismatch[is.na(mismatch)] <- FALSE
  # No penalty when the numeric distance (decay) already scored the mismatch.
  mismatch <- mismatch & !(geocoded$hn_diff > 0 & !is.na(geocoded$hn_diff))
  geocoded$house_number_score[mismatch] <-
    geocoded$house_number_score[mismatch] - house_number_penalty
  
  geocoded$house_number_score[geocoded$house_number_score < 0] <- 0
  
  # No house number given or detected: the score is not applicable.
  if (house_number == "") {
    geocoded$house_number_score[is.na(geocoded$hn_input)] <- NA_real_
  }
  
  hn_part <- pmax(geocoded$house_number_score, 0.5)^hierarchical_weight
  hn_part[is.na(hn_part)] <- 1
  geocoded$score <-
    pmax(geocoded$place_score, 0.5)^hierarchical_weight *
    pmax(geocoded$street_score, 0.5)^hierarchical_weight *
    hn_part
  
  # Build result with .x/.y column names that bkg_clean_matched_addresses expects
  result <- data.frame(
    .iid = geocoded$.iid,
    score = geocoded$score,
    place_score = geocoded$place_score,
    street_score = geocoded$street_score,
    house_number_score = geocoded$house_number_score,
    whole_address.x = geocoded$whole_address_in,
    whole_address.y = geocoded$whole_address_out,
    whole_address_add = geocoded$whole_address_add,
    RS = geocoded$RS,
    x = geocoded$x,
    y = geocoded$y,
    check.names = FALSE
  )
  
  result[[paste0(street, ".x")]] <- geocoded$street_raw
  result[[paste0(street, ".y")]] <- geocoded$street_out
  result[[paste0(street, ".cleaned")]] <- geocoded$street_clean
  if (house_number != "") {
    result[[paste0(house_number, ".x")]] <- geocoded$hn_input
    result[[paste0(house_number, ".y")]] <- geocoded$hn_out
    result[[paste0(house_number, ".cleaned")]] <- geocoded$hn_input_key
  }
  result[[paste0(zip_code, ".x")]] <- geocoded$zip_code_in
  result[[paste0(zip_code, ".y")]] <- geocoded$zip_code_out
  # zip_match_key/place_match_key were already computed once in
  # bkg_match_places_ddb() and survive into matched_data -- pulled in
  # directly here rather than round-tripped through the SQL above, since
  # they don't depend on anything the address-matching query computes.
  result[[paste0(zip_code, ".cleaned")]] <-
    matched_data$zip_match_key[match(geocoded$.iid, matched_data$.iid)]
  result[[paste0(place, ".x")]] <- geocoded$place_in
  result[[paste0(place, ".y")]] <- geocoded$place_out
  result[[paste0(place, ".cleaned")]] <-
    matched_data$place_match_key[match(geocoded$.iid, matched_data$.iid)]
  
  # Merge back with input to keep .iid alignment ----
  result <- merge(
    unique(matched_data[, ".iid", drop = FALSE]),
    result,
    by = ".iid",
    all.x = TRUE
  )
  
  # Rows dropped by the inner joins keep their input columns
  i <- match(result$.iid, matched_data$.iid)
  fill <- function(col, val) {
    if (is.null(val)) return(invisible())
    na <- is.na(result[[col]])
    result[[col]][na] <<- as.character(val[i][na])
  }
  fill("whole_address.x", matched_data$whole_address_in)
  fill(paste0(street, ".x"), matched_data$street_raw)
  fill(paste0(street, ".cleaned"), matched_data$street_clean)
  if (house_number != "") {
    fill(paste0(house_number, ".x"), matched_data$hn_input)
    fill(paste0(house_number, ".cleaned"), matched_data$hn_input_key)
  }
  fill(paste0(zip_code, ".x"), matched_data[[zip_code]])
  fill(paste0(zip_code, ".cleaned"), matched_data$zip_match_key)
  fill(paste0(place, ".x"), matched_data[[place]])
  fill(paste0(place, ".cleaned"), matched_data$place_match_key)
  
  n_geocoded <- sum(!is.na(result$RS))
  
  if (isTRUE(verbose)) {
    if (!n_geocoded) {
      cli::cli_warn("No address could be geocoded. Check your input!")
    } else if (n_geocoded == length(unique(matched_data$.iid))) {
      cli::cli_alert_success("All place-matched addresses could be geocoded.")
    } else {
      cli::cli_alert_info(paste(
        "{.val {n_geocoded}} out of",
        "{.val {nrow(matched_data)}} place-matched address{?es} could be geocoded."
      ))
    }
  }
  
  result
}


# Step 3: cleaning up the matched result ----

bkg_clean_matched_addresses <- function(messy_data, cols, identifiers, verbose) {
  street <- cols[1]
  house_number <- ifelse(length(cols) == 4, cols[2], "")
  zip_code <- ifelse(length(cols) == 4, cols[3], cols[2])
  place <- ifelse(length(cols) == 4, cols[4], cols[3])
  
  if (isTRUE(identifiers)) {
    identifiers <- c("rs", "nuts", "inspire")
  }
  
  if (isTRUE(verbose)) {
    cli::cli_progress_step(
      msg = "Cleaning up geocoding output...",
      msg_done = "Cleaned up geocoding output.",
      msg_failed = "Failed to clean up geocoding output."
    )
  }
  
  is_out <- grepl("\\.y$", names(messy_data))
  is_inp <- grepl("\\.x$", names(messy_data))
  is_cleaned <- grepl("\\.cleaned$", names(messy_data))
  new_out <- gsub("\\.y$", "_output", names(messy_data)[is_out])
  new_in <- gsub("\\.x$", "_input", names(messy_data)[is_inp])
  new_cleaned <- gsub("\\.cleaned$", "_cleaned", names(messy_data)[is_cleaned])
  names(messy_data)[is_out] <- new_out
  names(messy_data)[is_inp] <- new_in
  names(messy_data)[is_cleaned] <- new_cleaned
  
  # Clean dataset
  clean_data <- tibble::tibble(
    .iid = messy_data$.iid,
    score = messy_data$score,
    place_score = messy_data$place_score,
    street_score = messy_data$street_score,
    house_number_score = messy_data$house_number_score,
    address_input = paste_na(
      messy_data$whole_address_input,
      messy_data[[paste0(zip_code, "_input")]],
      messy_data[[paste0(place, "_input")]]
    ),
    street_input = messy_data[[paste0(street, "_input")]],
    house_number_input = if (house_number != "") {
      messy_data[[paste0(house_number, "_input")]]
    },
    zip_code_input = messy_data[[paste0(zip_code, "_input")]],
    place_input = messy_data[[paste0(place, "_input")]],
    # The value actually used for matching, after any input fixes --
    # distinct from BOTH address_input (raw) and address_output (the
    # match). Makes a fix bug visible directly, not just as an
    # unexplained score change.
    address_cleaned = paste_na(
      messy_data[[paste0(street, "_cleaned")]],
      if (house_number != "") messy_data[[paste0(house_number, "_cleaned")]],
      messy_data[[paste0(zip_code, "_cleaned")]],
      messy_data[[paste0(place, "_cleaned")]]
    ),
    street_cleaned = messy_data[[paste0(street, "_cleaned")]],
    house_number_cleaned = if (house_number != "") {
      messy_data[[paste0(house_number, "_cleaned")]]
    },
    zip_code_cleaned = messy_data[[paste0(zip_code, "_cleaned")]],
    place_cleaned = messy_data[[paste0(place, "_cleaned")]],
    # trimws(): place_add is "" (not NA) when the raw data says "Ortsteil
    # unbekannt", leaving a trailing space in whole_address_add.
    address_output = trimws(messy_data$whole_address_add),
    street_output = messy_data[[paste0(street, "_output")]],
    house_number_output = if (house_number != "") {
      messy_data[[paste0(house_number, "_output")]]
    },
    zip_code_output = messy_data[[paste0(zip_code, "_output")]],
    place_output = messy_data[[paste0(place, "_output")]],
    RS  = messy_data$RS,
    AGS = paste0(
      substr(messy_data$RS, 1, 5), substr(messy_data$RS, 10, 12)
    ),
    VWG = substr(messy_data$RS, 1, 9),
    KRS = substr(messy_data$RS, 1, 5),
    RBZ = substr(messy_data$RS, 1, 3),
    STA = substr(messy_data$RS, 1, 2),
    x = messy_data$x,
    y = messy_data$y,
    address_date = "April, 2025",
    ags_date = "January 01, 2025",
    source = "\u00a9 GeoBasis-DE / BKG, Deutsche Post Direkt GmbH, Statistisches Bundesamt, Wiesbaden (2025)"
  )
  
  # Suppresses sf::st_as_sf()'s harmless "no non-missing arguments to
  # min/max" warning on zero-row input (e.g. nothing place-matched) --
  # the result is still a valid empty sf object.
  clean_data <- withCallingHandlers(
    sf::st_as_sf(
      clean_data,
      coords = c("x", "y"),
      crs = 25832,
      remove = TRUE,
      na.fail = FALSE
    ),
    warning = function(w) {
      if (grepl("no non-missing arguments to (min|max)", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
  
  if ("inspire" %in% identifiers) {
    clean_data <- tibble::add_column(
      clean_data,
      Gitter_ID_1km = spt_create_inspire_ids(data = clean_data, type = "1km"),
      Gitter_ID_100m = spt_create_inspire_ids(data = clean_data, type = "100m"),
      .after = "STA"
    )
  }
  
  if ("nuts" %in% identifiers) {
    check_loadable("ffm", "link NUTS codes")
    krs <- ffm::bkg_admin(scale = "5000", ars %in% unique(clean_data$KRS))
    krs <- sf::st_drop_geometry(krs[c("ars", "nuts")])
    nuts <- merge(clean_data, krs, by.x = "KRS", by.y = "ars", all.x = TRUE)$nuts
    clean_data <- tibble::add_column(
      clean_data,
      nuts3 = nuts,
      nuts2 = substr(nuts, 1, 4),
      nuts1 = substr(nuts, 1, 3),
      .after = "STA"
    )
  }
  
  if (!"rs" %in% identifiers) {
    clean_data[c("RS", "VWG", "KRS", "RBZ", "STA", "AGS")] <- NULL
  }
  
  if (isTRUE(verbose)) {
    cli::cli_progress_done()
  }
  
  clean_data
}
