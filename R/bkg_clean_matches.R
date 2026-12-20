.address_date <- "April, 2025"
.ags_date <- "January 01, 2025"
.data_source <- paste0(
  "\u00a9 GeoBasis-DE / BKG, Deutsche Post Direkt GmbH, ",
  "Statistisches Bundesamt, Wiesbaden (2025)"
)


bkg_clean_matched_addresses <- function(messy_data, identifiers, verbose) {
  if (isTRUE(identifiers)) {
    identifiers <- c("rs", "nuts", "inspire")
  }
  
  cli(
    msg = "Cleaning up geocoding output...",
    msg_done = "Cleaned up geocoding output.",
    msg_failed = "Failed to clean up geocoding output.",
    type = "progress_step"
  )

  # House number columns are absent if the input had no separate column
  m <- messy_data
  clean_data <- tibble::tibble(
    .iid = m$.iid,
    score = m$score,
    place_score = m$place_score,
    street_score = m$street_score,
    house_number_score = m$house_number_score,
    address_input = paste_na(m$whole_address_input, m$zip_code_input, m$place_input),
    street_input = m$street_input,
    house_number_input = m$house_number_input,
    zip_code_input = m$zip_code_input,
    place_input = m$place_input,
    address_cleaned = paste_na(
      m$street_cleaned, m$house_number_cleaned, m$zip_code_cleaned, m$place_cleaned
    ),
    street_cleaned = m$street_cleaned,
    house_number_cleaned = m$house_number_cleaned,
    zip_code_cleaned = m$zip_code_cleaned,
    place_cleaned = m$place_cleaned,
    address_output = trimws(m$whole_address_add),
    street_output = m$street_output,
    house_number_output = m$house_number_output,
    zip_code_output = m$zip_code_output,
    place_output = m$place_output,
    rs  = m$RS,
    ags = div_key(m$RS, "ags"),
    vwg = div_key(m$RS, "vwg"),
    krs = div_key(m$RS, "krs"),
    rbz = div_key(m$RS, "rbz"),
    sta = div_key(m$RS, "sta"),
    x = m$x,
    y = m$y,
    address_date = .address_date,
    ags_date = .ags_date,
    source = .data_source
  )
  
  clean_data <- muffle(
    sf::st_as_sf(
      clean_data,
      coords = c("x", "y"),
      crs = 25832,
      remove = TRUE,
      na.fail = FALSE
    ),
    trigger = ~grepl("no non-missing arguments", conditionMessage(.x))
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
    ars <- NULL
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
  
  cli(type = "progress_done")
  clean_data
}


div_key <- function(rs, key = "ags") {
  switch(
    key,
    ags = ifelse(
      is.na(rs), NA_character_,
      paste0(substr(rs, 1, 5), substr(rs, 10, 12))
    ),
    vwg = substr(rs, 1, 9),
    krs = substr(rs, 1, 5),
    rbz = substr(rs, 1, 3),
    sta = substr(rs, 1, 2)
  )
}
