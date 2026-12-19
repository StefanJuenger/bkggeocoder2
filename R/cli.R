cli <- function(..., type = "inform", verbose = NULL, .envir = parent.frame()) {
  verbose <- verbose %||% get0("verbose", envir = .envir, ifnotfound = TRUE)
  if (!verbose) {
    return(invisible(NULL))
  }

  fun <- switch(
    type,
    info = cli::cli_alert_info,
    warning = cli::cli_alert_warning,
    danger = cli::cli_alert_danger,
    success = cli::cli_alert_success,
    step = cli::cli_progress_step,
    line = function(..., .envir) cli::cat_line(...),
    get0(sprintf("cli_%s", type), envir = getNamespace("cli"), mode = "function")
  )

  if (is.null(fun)) {
    cli::cli_abort("Verbosity function not found.", .internal = TRUE)
  }

  fun(..., .envir = .envir)
}


muffle <- function(expr, condition = "warning", trigger = ~TRUE) {
  trigger <- rlang::as_function(trigger)
  handler <- muffle_handler(trigger, condition)
  args <- list(expr = substitute(expr))
  args[[condition]] <- handler
  do.call(withCallingHandlers, args, envir = parent.frame())
}


muffle_handler <- function(trigger, condition) {
  function(cond) {
    if (trigger(cond)) {
      muffle <- switch(
        condition,
        message = "muffleMessage",
        warning = "muffleWarning"
      )
      
      if (!is.null(muffle) && !is.null(findRestart(muffle))) {
        invokeRestart(muffle)
      }
    }
  }
}