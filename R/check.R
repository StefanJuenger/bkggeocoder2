check_lgl <- function(x) {
  obj <- deparse(substitute(x))
  if (!is.logical(x) || is.na(x)) {
    cli::cli_abort("Argument `{obj}` must be a non-missing logical.")
  }
}


check_object <- function(x, cls) {
  obj <- deparse(substitute(x))
  if (!inherits(x, cls)) {
    cli::cli_abort("Argument `{obj}` must be a {.cls {cls}}.")
  }
}


check_vector <- function(x, ptype = NULL, size = NULL, allow_null = FALSE) {
  if (is.null(x) && allow_null) return()
  
  obj <- deparse(substitute(x))
  has_ptype <- vapply(
    ptype,
    function(ty) if (ty == "numeric") is.numeric(x) else identical(typeof(x), ty),
    logical(1)
  )
  if (!is.null(ptype) && !any(has_ptype)) {
    ptype <- cli::cli_vec(ptype, style = list(`vec-last` = " or "))
    cli::cli_abort("Argument `{obj}` must be a vector of type{?s} {ptype}.")
  }

  has_size <- vapply(size, function(s) length(x) == s, logical(1))
  if (!is.null(size) && !any(has_size)) {
    size <- cli::cli_vec(size, style = list(`vec-last` = " or "))
    cli::cli_abort("Argument `{obj}` must be of size {size}.")
  }
}


check_range <- function(x, min = NULL, max = NULL) {
  obj <- deparse(substitute(x))
  if (is.null(min) && !is.null(max) && x > max) {
    cli::cli_abort("Argument `{obj}` needs to a number less than or equal to {max}.")
  } else if (!is.null(min) && is.null(max) && x < min) {
    if (min == 0) {
      cli::cli_abort("Argument `{obj}` needs to be a non-negative number.")
    } else {
      cli::cli_abort("Argument `{obj}` needs to be a number greater than or equal to {min}.")
    }
  } else if (!is.null(min) && !is.null(max) && !between(x, min, max)) {
    cli::cli_abort("Argument `{obj}` must be a number between {min} and {max}.")
  }
}


check_database <- function(db_path) {
  version_file <- file.path(db_path, "version.dcf")
  if (!dir.exists(db_path) || !file.exists(version_file)) {
    cli::cli_abort(c(
      "No local address database found at:",
      " " = "{.path {db_path}}",
      "i" = "Build it first, e.g.:",
      " " = "{.code bkg_update_database(address_data_path = \"path/to/raw/csvs\")}"
    ))
  }
}