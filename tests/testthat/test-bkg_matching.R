local_duckdb_con <- function(envir = parent.frame()) {
  # suppressMessages(): duckdb::duckdb() prints a one-time notice on the
  # first connection in a fresh R session (see the same fix in
  # bkg_geocode_offline.R/bkg_database.R) -- suppressed here too so it
  # can't unexpectedly surface during some other test's output-checking
  # assertion, depending on test execution order.
  con <- suppressMessages(DBI::dbConnect(duckdb::duckdb()))
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = envir)
  con
}

sql_eval <- function(con, expr) {
  DBI::dbGetQuery(con, sprintf("SELECT %s AS x", expr))$x
}

test_that("nk() transliterates German umlauts and sharp s in SQL", {
  con <- local_duckdb_con()
  expect_equal(sql_eval(con, nk("'Müllerstraße'")), "muellerstrasse")
  expect_equal(sql_eval(con, nk("'GRÖSSE'")), "groesse")
})

test_that("nk_plain() additionally strips all non-alphanumeric characters", {
  con <- local_duckdb_con()
  expect_equal(sql_eval(con, nk_plain("'Bad Homburg'")), "badhomburg")
  expect_equal(sql_eval(con, nk_plain("'10/2'")), "102")
})

test_that("nk_street() reduces 'strasse'/'weg' at word boundaries", {
  con <- local_duckdb_con()
  expect_equal(sql_eval(con, nk_street("'Musterstraße'")), "musterx")
  expect_equal(sql_eval(con, nk_street("'Bahnhofsweg'")), "bahnhofsy")
  expect_equal(sql_eval(con, nk_street("'Hauptstraße 12'")), "hauptx12")
})

test_that("nk_tokens() splits, expands and normalizes street names", {
  con <- local_duckdb_con()
  tok <- function(x) {
    DBI::dbGetQuery(con, sprintf("SELECT %s AS x", nk_tokens(sprintf("'%s'", x))))$x[[1]]
  }
  expect_equal(tok("A.-v.-Humboldt-Str."), c("a", "v", "humboldt", "strasse"))
  expect_equal(tok("Frankstr."), c("frank", "strasse"))
  expect_equal(tok("Hauptstraße"), c("haupt", "strasse"))
  expect_equal(tok("Am Hauborn"), c("am", "hauborn"))
})

test_that("tokenize rescues abbreviated street names", {
  con <- local_duckdb_con()
  dir <- withr::local_tempdir()
  part <- file.path(dir, "ga", "place_slug=x")
  dir.create(part, recursive = TRUE)
  st <- c("Alexander-von-Humboldt-Stra\u00dfe", "Am Hauborn", "Hauptstra\u00dfe", "Bahnhofstra\u00dfe")
  ref <- data.frame(
    street = st, zip_code = "12345", place = "X", house_number_full = "1",
    whole_address = paste(st, "1"), whole_address_add = NA_character_,
    RS = "1", x = "1", y = "1"
  )
  DBI::dbWriteTable(con, "ref", ref)
  DBI::dbExecute(con, sprintf(
    "COPY ref TO '%s' (FORMAT parquet)", file.path(part, "a.parquet")
  ))
  mk <- function(s) {
    data.frame(
      .iid = 1, place_slug = "x", zip_code_matched = "12345",
      street_cleaned = s, house_number_cleaned = "1",
      street_input = s, house_number_input = "1",
      whole_address_input = paste(s, "1"), zip_code_input = "12345",
      place_input = "X"
    )
  }
  inp <- mk("A.-v.-Humboldt-Str.")
  off <- query_addresses(con, inp, dir, FALSE, 0.02, tokenize = FALSE)
  on <- query_addresses(con, inp, dir, FALSE, 0.02, tokenize = TRUE)
  expect_equal(on$street_output, st[1])
  expect_gt(on$street_score, off$street_score)
  expect_gte(on$street_score, 0.9)

  noisy <- mk("Altstadt, Ecke Hauptstr.")
  on2 <- query_addresses(con, noisy, dir, FALSE, 0.02, tokenize = TRUE)
  expect_equal(on2$street_output, st[3])
  expect_gt(on2$street_score, 0.7)
})

test_that("tokenize does not let an initial or a fuzzy word claim a rare word", {
  con <- local_duckdb_con()
  dir <- withr::local_tempdir()
  part <- file.path(dir, "ga", "place_slug=x")
  dir.create(part, recursive = TRUE)
  st <- c(
    "Hoffmann-von-Fallersleben-Straße", "Allerseelenstraße",
    "Hauptstraße", "Bahnhofstraße", "Am Hauborn", "Lindenweg"
  )
  ref <- data.frame(
    street = st, zip_code = "12345", place = "X", house_number_full = "1",
    whole_address = paste(st, "1"), whole_address_add = NA_character_,
    RS = "1", x = "1", y = "1"
  )
  DBI::dbWriteTable(con, "ref", ref)
  DBI::dbExecute(con, sprintf(
    "COPY ref TO '%s' (FORMAT parquet)", file.path(part, "a.parquet")
  ))
  mk <- function(s) {
    data.frame(
      .iid = 1, place_slug = "x", zip_code_matched = "12345",
      street_cleaned = s, house_number_cleaned = "1",
      street_input = s, house_number_input = "1",
      whole_address_input = paste(s, "1"), zip_code_input = "12345",
      place_input = "X"
    )
  }
  q <- function(s) query_addresses(con, mk(s), dir, FALSE, 0.02, tokenize = TRUE)
  expect_equal(q("H.-v.-Fallersleben-Str.")$street_output, st[1])
  expect_false(q("A.-v.-Fallersleben-Str.")$street_output == st[2])
})
