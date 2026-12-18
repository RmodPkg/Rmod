#' Compile and run Rmod model files directly in RStudio
#'
#' @description In RStudio the Rmod package will create Addin entries that
#' allow users to compile and run an active Rmod file directly from the editor pane.
#'
#' @name rs_addins
#'
#' @keywords internal
NULL

#' @rdname rs_addins
#' @usage
#' # Addins -> Run Rmod: Runs the active Rmod model file
#' rs_addin0_run()
#' @export
rs_addin0_run = function() { # nocov start
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return()
  tryCatch(compileRmod(rstudioapi::documentPath(), envir = parent.frame()), error = function(e) {
    if (inherits(e, "error") && !inherits(e, "Rmod_error")) message(paste0(e))
  })
} # nocov end

#' @rdname rs_addins
#' @usage
#' # Addins -> Run Rmod: Runs the active Rmod model file using C++
#' rs_addin1_runcpp()
#' @export
rs_addin1_runcpp = function() { # nocov start
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return()
  tryCatch(compileRmod(rstudioapi::documentPath(), cpp = TRUE, envir = parent.frame()), error = function(e) {
    if (inherits(e, "error") && !inherits(e, "Rmod_error")) message(paste0(e))
  })
} # nocov end

#' @rdname rs_addins
#' @usage
#' # Addins -> Load Rmod: Load the active Rmod model file
#' rs_addin2_load()
#' @export
rs_addin2_load = function() { # nocov start
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return()
  tryCatch(compileRmod(rstudioapi::documentPath(), run = FALSE, envir = parent.frame()), error = function(e) {
    if (inherits(e, "error") && !inherits(e, "Rmod_error")) message(paste0(e))
  })
} # nocov end

#' @rdname rs_addins
#' @usage
#' # Addins -> Load Rmod: Load the active Rmod model file using C++
#' rs_addin3_loadcpp()
#' @export
rs_addin3_loadcpp = function() { # nocov start
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return()
  tryCatch(compileRmod(rstudioapi::documentPath(), run = FALSE, cpp = TRUE, envir = parent.frame()), error = function(e) {
    if (inherits(e, "error") && !inherits(e, "Rmod_error")) message(paste0(e))
  })
} # nocov end

#' @rdname rs_addins
#' @usage
#' # Addins -> Compile Rmod to script: Compiles the active Rmod model file to R-scripts
#' rs_addin4_write()
#' @export
rs_addin4_write = function() { # nocov start
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return()
  tryCatch(compileRmod(rstudioapi::documentPath(), write = TRUE, envir = parent.frame()), error = function(e) {
    if (inherits(e, "error") && !inherits(e, "Rmod_error")) message(paste0(e))
  })
} # nocov end

#' @rdname rs_addins
#' @usage
#' # Addins -> Compile Rmod to C++ package: Creates an Rcpp package
#' #           from the active Rmod model file
#' rs_addin5_writecpp()
#' @export
rs_addin5_writecpp = function() { # nocov start
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return()
  tryCatch(compileRmod(rstudioapi::documentPath(), write = TRUE, cpp = TRUE, envir = parent.frame()), error = function(e) {
    if (inherits(e, "error") && !inherits(e, "Rmod_error")) message(paste0(e))
  })
} # nocov end

#' @rdname rs_addins
#' @usage
#' # Addins -> Pre-process Rmod: Pre-processes the active Rmod model file
#' rs_addin6_preproc()
#' @export
rs_addin6_preproc = function() { # nocov start
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return()
  tryCatch(print(preprocRmod(rstudioapi::documentPath(), envir = parent.frame())), error = function(e) {
    if (inherits(e, "error") && !inherits(e, "Rmod_error")) message(paste0(e))
  })
} # nocov end
