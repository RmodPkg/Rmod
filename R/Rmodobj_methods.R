#' @export
summary.Rmodobj = function(object, ...) {

  x = list(
    modname      = object$file$modname,
    location     = object$file$location,
    num_eq       = length(object$model$str),
    num_endovars = length(object$Rmodctrl$dyncollect$vars),
    num_predets  = length(object$predets$names),
    num_exovars  = length(object$Rmodctrl$dyncollect$exovars),
    num_params   = length(object$Rmodctrl$dyncollect$params),
    num_funcs    = length(object$func$names),
    num_calib_eq = length(object$model$calib_str),
    num_calib_blocks = length(object$calib$partinfo),
    is_dynamic   = object$Rmodctrl$is_dynamic
  )

  class(x) = "summary.Rmodobj"
  return(x)
}

#' @export
print.summary.Rmodobj = function(x, ...) {

  catw(fmtcode("Summary of "), fmtlin(x$modname), fmtcode(" compiled from "), fmtlin(x$location))
  cat("\n")
  catw(fmtcode("# of equations:               "), x$num_eq, "\n", sep = "")
  catw(fmtcode("# of endogenous variables:    "), x$num_endovars, fmtcode(" (of which predetermined: "), x$num_predets, ")\n", sep = "")
  catw(fmtcode("# of exogenous variables:     "), x$num_exovars, "\n", sep = "")
  catw(fmtcode("# of parameters:              "), x$num_params, "\n", sep = "")
  catw(fmtcode("# of user functions:          "), x$num_funcs, "\n", sep = "")
  catw(fmtcode("# of calibration equations:   "), x$num_calib_eq, "\n", sep = "")
  catw(fmtcode("# of calibration blocks:      "), x$num_calib_blocks, "\n\n", sep = "")
  catw(fmtcode("The model is "), if (x$is_dynamic) paste0("dynamic.", fmtcode(" Run calib() for information on the system's dynamics.")) else "static.", "\n\n", sep = "")

  return(invisible(x))
}

#' @export
print.Rmodobj = function(x, ...) {

  x_name = deparse1(substitute(x))

  catw(fmtcode("Rmod model object of model: "), fmtlin(x$file$modname))
  cat("\n")

  catw(length(x$model$str), fmtcode(paste0(" equations [", x_name, "$model$str]:")))
  sapply(seq_along(x$model$str), function(i) {cat("  "); catw(fmtcode(paste0("Eq. ", i, ": ")), x$model$str[i])})
  cat("\n")

  catw(length(x$Rmodctrl$dyncollect$vars), fmtcode(paste0(" endogenous variables [", x_name, "$Rmodctrl$dyncollect$vars]:")))
  cat("  "); catw(paste(x$Rmodctrl$dyncollect$vars, collapse = " "))
  cat("\n")

  catw(length(x$Rmodctrl$dyncollect$exovars), fmtcode(paste0(" exogenous variables [", x_name, "$Rmodctrl$dyncollect$exovars]:")))
  if (length(x$Rmodctrl$dyncollect$exovars) > 0) {
    cat("  "); catw(paste(x$Rmodctrl$dyncollect$exovars, collapse = " "))
    cat("\n")
  }

  catw(length(x$Rmodctrl$dyncollect$params), fmtcode(paste0(" parameters [", x_name, "$Rmodctrl$dyncollect$params]:")))
  if (length(x$Rmodctrl$dyncollect$params) > 0) {
    cat("  "); catw(paste(x$Rmodctrl$dyncollect$params, collapse = " "))
    cat("\n")
  }

  catw(length(x$func$names), fmtcode(paste0(" user functions [", x_name, "$func$callnames]:")))
  if (length(x$func$names) > 0) {
    cat("  "); catw(paste(x$func$callnames, collapse = " "))
    cat("\n")
  }

  catw(length(x$model$calib_str), fmtcode(paste0(" calib equations [", x_name, "$model$calib_str]:")))
  sapply(seq_along(x$model$calib_str), function(i) {cat("  "); catw(fmtcode(paste0("Calib eq. ", i, ": ")), x$model$calib_str[i])})
  cat("\n")

  catw(length(x$calib$unknowns), fmtcode(paste0(" unknowns of calib system [", x_name, "$calib$unknowns]:")))
  if (length(x$calib$unknowns) > 0) {
    cat("  "); catw(paste(x$calib$unknowns, collapse = " "))
    cat("\n")
  }

  return(invisible(x))
}

#' @export
as.list.Rmodobj = function(x, ...) unclass(x, ...)

#' @export
as.list.summary.Rmodobj = function(x, ...) unclass(x, ...)

#' @export
plot.Rmodobj = function(x, ...) {

  if (!requireNamespace("igraph", quietly = TRUE)) {
    cli::cli_alert_warning("Plotting the calibration graph requires the 'igraph' package.")
  } else {
    args = list(
      layout             = x$calib$layout,
      vertex.color       = "#35a0b1",
      vertex.frame.color = NA,
      vertex.label.color = "black",
      edge.arrow.size    = 0.7
    )
    do.call(igraph::plot.igraph, c(list(x$calib$graph), args, list(...)))
  }
}
