#' Compile an Rmod model file to executable R code
#'
#' @description This is the key function of the \link{Rmod} package which
#' reads an abstract model description from an Rmod model file,
#' creates an Rmod object, and converts this into executable R (or C++) code.
#'
#' @param filename Name and location of an Rmod file. If the file name is passed without directory,
#' first the working directory and then the examples directory of the installed Rmod package are used as fall-backs.
#'
#' @param run Directly run generated R code? `TRUE`, `FALSE`, or `"no_load"` to only return the Rmod object without loading it. (default = `TRUE`)
#'
#' @param write Convert compiled Rmod object to R-scripts. (default = `FALSE`)
#' If `TRUE` then `run = FALSE` is automatically set.
#'
#' @param writepath Path to where the R-scripts should be generated (if `write == TRUE`).
#' If empty or missing, creates a sub-directory with the Rmod name where the Rmod file is located. (default = `""`)
#'
#' @param standalone Produces code that does not require the `Rmod` package for running a model.
#' This is only relevant if `write == TRUE`. If `cpp == FALSE` this will create an additional R-script (`solver.R`).
#' If `cpp == TRUE` this implies that no precompiled libraries or headers are used. (default = `FALSE`)
#'
#' @param annotate Adds model-specific comments to generated code. (default = `TRUE`)
#'
#' @param deriv_type Which differentiation tool to use: `"Deriv"` or `"AD"`. (default = `"Deriv"`)
#'
#' @param deriv_type_calib Which differentiation tool to use for calibration: `"Deriv"` or `"AD"`. (default = `"AD"`)
#'
#' @param calib_blocks Use partition of calibration system in sequential subsystems. (default = `TRUE`)
#'
#' @param calib_elim_explicit Eliminate explicit solutions from calibration system (if possible) to allow for better partitioning.
#' However, having more partitions typically implies more complicated algebraic terms being involved. (default = `FALSE`)
#'
#' @param use_cache Cache the individual derivatives of model Jacobians computed by `"Deriv"`. (default = `TRUE`)
#'
#' @param cpp Generate C++ code (if in combination with `write == TRUE` creates an R/C++ package). (default = `FALSE`)
#'
#' @param noinstall If `cpp == TRUE` and `write == TRUE`, `noinstall == TRUE` will generate the R/C++-package
#' but without installation. If `cpp == FALSE` and `write == TRUE`, `noinstall == TRUE` will prevent the recommended automatic
#' restart of the R session. (default = `FALSE`)
#'
#' @param block_masked Aborts compilation if a model object's name is already masked by a loaded object, such as a base function. (default = `TRUE`)
#'
#' @param envir Environment to which model variables and user functions are assigned if model is loaded or run.
#' (default = `parent.frame()`, i.e. the calling environment)
#'
#' @param verbose Report compilation steps? If `FALSE` there will only be error messages. (default = `TRUE`)
#'
#' @returns An Rmod object (invisibly). If the model is loaded or run, model variables and user functions are assigned to `envir`.
#'
#' @details The `deriv_type` options allow for a trade-off between computation at compile-time versus run-time.
#' `"Deriv"` uses symbolic differentiation with algebraic simplifications and intermediate terms and is a pure R-implementation.
#' This typically implies the longest compile-time but the fastest run-time.
#' `"AD"` (automatic differentiation) does not compute any derivatives at compile-time, which results in the shortest compile-time but the longest run-time.
#' Automatic differentiation is implemented via dual numbers. Running a model in `R` makes use of the `dual` package.
#' Running a model in C++ uses the dual number implementation from `Eigen`.
#'
#' The options `annotate`, `calib_blocks`, `deriv_type`, `deriv_type_calib`, `use_cache`, and `block_masked` can also be set in an Rmod file in the `option` section.
#' Explicitly using these options as a function argument in `compileRmod()` will have precedence.
#'
#' If `cpp == TRUE`, the compiler output of the on-the-fly C++ compilation is hidden by default (compiler messages are still shown if the compilation fails).
#' To always show the full compiler output, including warnings, set the environment variable `RMOD_RCPP_SHOWOUTPUT` to any non-empty value,
#' e.g. via `Sys.setenv(RMOD_RCPP_SHOWOUTPUT = "TRUE")`.
#'
#' @examples
#' \dontrun{
#'
#' compileRmod("~/models/mymodel.Rmod")
#' compileRmod("mymodel.Rmod")
#' }
#'
#' @seealso \link{Rmod} for how to write an Rmod model file.
#'
#' @export
#'
compileRmod = function(filename,
                       run           = TRUE,  # options: TRUE, FALSE, "no_load"
                       write         = FALSE,
                       writepath     = "",    # default is sub-directory of Rmod file
                       standalone    = FALSE,
                       annotate,
                       deriv_type,
                       deriv_type_calib,
                       calib_blocks,
                       calib_elim_explicit,
                       use_cache,
                       cpp           = FALSE,
                       noinstall     = FALSE, # include in 'cpp' argument similar to `run`?
                       block_masked  = TRUE,
                       envir         = parent.frame(),
                       verbose       = TRUE)

{
  tryCatch({Rmodobj = genRmodobj(filename, annotate, deriv_type, deriv_type_calib, calib_blocks, calib_elim_explicit, use_cache, block_masked, envir, verbose, preproc_only = FALSE)},
            error = function(e) {
              if (!inherits(e, "Rmod_error")) message(capture.output(print(e))) # print error message if not a 'handled' Rmod_error
              cli::cli_alert_danger("Compilation aborted!\n")
              stop0(errorclass = attr(e, "class"))
           })

  option_choices        = list()
  option_choices$run    = c(TRUE, FALSE, "no_load")

  check.arg(run, option_choices[["run"]])

  if (write) run    = FALSE
  no_load = (run == "no_load")

  if (no_load) return(invisible(Rmodobj))
  if (run) runRmodobj(Rmodobj, cpp = cpp, standalone = standalone, envir = envir, verbose = verbose)
  if (!run && !write) loadRmodobj(Rmodobj, cpp = cpp, standalone = standalone, envir = envir, verbose = verbose)
  if (write) writeRmodobj(Rmodobj, writepath = writepath, standalone = standalone, cpp = cpp, noinstall = noinstall, verbose = verbose)

  return(invisible(Rmodobj))
}

#' @title Use an Rmod object
#' @name Rmodobj
#'
#' @description When `compileRmod()` generates a model from an Rmod file it stores
#' the information in an Rmod object (that is invisibly returned from `compileRmod()`).
#' The Rmod object is simply a nested named list. Instead of letting `compileRmod()`
#' directly run or write a model, this process can be split into steps: assign the
#' Rmod object returned from `compileRmod()` to a variable, and then use either
#' `loadRmodobj()`, `runRmodobj()` or `writeRmodobj()` on that variable.
#'
#' @details It is advisable to generate the Rmod object using `compileRmod()` with
#' the `run = "no_load"` argument. Note that when using `writeRmodobj()` the option
#' `write` is implicitly set to `TRUE`.
#'
#' @param Rmodobj An Rmod object (named nested list) as created by `compileRmod()`.
#'
#' @inherit compileRmod params
#'
#' @examples
#' \dontrun{
#'
#' mymodel = compileRmod("mymodel.Rmod", run = "no_load")
#' runRmodobj(mymodel)
#' }
#'
NULL

#' @rdname Rmodobj
#' @export
loadRmodobj = function(Rmodobj, cpp = FALSE, standalone = FALSE, envir = parent.frame(), verbose = TRUE) {

  # assigning to memory
  if (verbose) cli::cli_h1("Loading generated model: " %+%  Rmodobj[["file"]][["modname"]] %+% "\n")

  Rmodobj2mem(Rmodobj, cpp = cpp, standalone = standalone, verbose = verbose, envir = envir)
  if (verbose) cli::cli_alert_success("Rmod-object" %+% (if (cpp) " compiled to C++ and" else "") %+% " loaded to memory.\n")

}

#' @rdname Rmodobj
#' @export
writeRmodobj = function(Rmodobj, writepath = "", standalone = FALSE, cpp = FALSE, noinstall = FALSE, verbose = TRUE) {

  # writing model to disk
  if (verbose) cli::cli_h1("Writing generated model: " %+%  Rmodobj[["file"]][["modname"]] %+% "\n")

  if (writepath == "") writepath = file.path(Rmodobj[["file"]][["path"]], Rmodobj[["file"]][["modname"]])
  exmdir = file.path(system.file(package = "Rmod"), "examples")
  if (substr(writepath, 1, min(nchar(exmdir), nchar(writepath))) == exmdir) {
    stoperr("access", "Writing into '{exmdir}' is prohibited. Set a different 'writepath'.\n")
  }

  if (!cpp) {
    Rmodobj2files(Rmodobj, writepath, standalone, cpp = FALSE, verbose = verbose)
    if (verbose) cli::cli_alert_success("Scripts from Rmod-object created and written to {fmtlin(writepath)}.\n")
  } else {
    Rmodobj2Rcpppkg(Rmodobj, writepath, standalone, noinstall = noinstall, verbose = verbose)
    if (verbose) cli::cli_alert_success("R/C++ package created from Rmod-object and written to {fmtlin(writepath)}.\n")
  }

  # recommend restarting R session
  if ((cpp && !noinstall) || (!cpp && standalone && !noinstall)) {
    cli::cli_alert_info("It is highly recommended to restart R.\n")
  }
}

#' @rdname Rmodobj
#' @export
runRmodobj = function(Rmodobj, cpp = FALSE, standalone = FALSE, envir = parent.frame(), verbose = TRUE) {

  # assigning to memory
  loadRmodobj(Rmodobj, cpp = cpp, standalone = standalone, envir = envir, verbose = verbose)

  # running model in memory
  if (verbose) cli::cli_h1("Running generated model: " %+%  Rmodobj[["file"]][["modname"]] %+% "\n")

  if (!requireNamespace("Matrix", quietly = TRUE)) {
    stoperr("dependencies", "Running a model in R requires the 'Matrix' package!\n")
  } else if (!requireNamespace("geigen", quietly = TRUE)) {
    stoperr("dependencies", "Running a model in R requires the 'geigen' package!\n")
  } else if ((!requireNamespace("dual", quietly = TRUE)) && (Rmodobj[["option"]][["use.ad"]] || Rmodobj[["option"]][["use.ad.calib"]])) {
    stoperr("dependencies", "Running a model in R with the option 'deriv_type = \"AD\"' requires the 'dual' package!\n")
  } else {
    invisible(eval(parse(text = Rmodnamespace(Rmodobj[["run"]][["str"]])), envir = envir))
  }
}

# internal call from compileRmod() to create an Rmod object
genRmodobj = function(filename,
                      annotate,
                      deriv_type,
                      deriv_type_calib,
                      calib_blocks,
                      calib_elim_explicit,
                      use_cache,
                      block_masked,
                      envir,
                      verbose = TRUE,
                      preproc_only = FALSE,
                      skip_jac = FALSE)
{

  cpp = TRUE # Always create Rmodobj with C++ code, even if object is later only run in R (better portability)
             # Option is internally still available.

  # define model object list
  Rmodobj       = list()

  # define default options
  option_default = list()
  option_choices = list()

  option_default$annotate     = TRUE
  option_default$deriv_type   = "Deriv"
  option_default$deriv_type_calib = "AD"
  option_default$calib_blocks = TRUE
  option_default$calib_elim_explicit = FALSE
  option_default$use_cache    = TRUE
  option_default$block_masked  = TRUE

  option_choices$annotate     = c(TRUE, FALSE)
  option_choices$deriv_type   = c("Deriv", "AD")
  option_choices$deriv_type_calib = c("Deriv", "AD")
  option_choices$calib_blocks = c(TRUE, FALSE)
  option_choices$calib_elim_explicit = c(TRUE, FALSE)
  option_choices$use_cache    = c(TRUE, FALSE)
  option_choices$block_masked = c(TRUE, FALSE)

  defaultguess = 0.5 # for calib
  defaultguess_text = strrepl(format(round(defaultguess, 6), nsmall = 6), "(?<=\\.)([0-9])(0*$)", "\\1") # cut trailing zeros, but at least print one digit # nolint

  start_time = Sys.time()

  # check file extension
  if (!tools::file_ext(basename(filename)) %in% c("Rmod", "rmod", "")) {
    stoperr("input", "{filename} is not a valid Rmod-file!")
  }

  # headline
  tmp_Rmodpkg = "Rmod v" %+% packageVersion("Rmod") #nolint
  if (verbose) cli::cli_h1("Compiling '" %+% cleanfilename(filename) %+% "' with {fmtlin(tmp_Rmodpkg)}")

  # read Rmod, extract blocks, run and prerun ----------------------------------

  # reading Rmod file
  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Reading Rmod file ...",
                                      msg_done = "Rmod file read.",
                                      msg_failed = "Reading Rmod file failed.")

  # read Rmod file and write content to ...$file
  Rmodobj$file = readRmod(filename, verbose)
  orig_info = list(list(Rmodobj[["file"]][["str"]]), Rmodobj[["file"]][["location"]]) # usually passed to Rmoderr()

  # pre-process @INCLUDE(...)
  tmp_out = preproc_include(Rmodobj[["file"]][["str_raw"]], Rmodobj$file$path, orig_info)
  Rmodobj[["file"]][["str_raw"]] = tmp_out[[1]]
  orig_info = tmp_out[[2]]

  if (verbose) cli::cli_progress_done()

  # info after reading Rmod file
  if (dirname(Rmodobj$file$location) == file.path(system.file(package = "Rmod"), "examples") && verbose) {
    cli::cli_alert_info("Info: Falling back to package's 'examples' folder.")
  }

  # extract Rmod blocks
  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Extracting blocks ...",
                                      msg_done = "Blocks extracted.",
                                      msg_failed = "Block extraction failed.")

  Rmodobj[["file"]][["str_blocks"]] = blockRmod(Rmodobj[["file"]][["str_raw"]])

  # check if required blocks exist
  required_blocks = c("model")
  block_names = names(Rmodobj[["file"]][["str_blocks"]])
  tmp_missing_block_count = 0

  for (block in required_blocks) {
    if (!(block %in% block_names)) {
      cli::cli_text(printerr("grammar", "No '{block}' keyword found!"))
      tmp_missing_block_count = tmp_missing_block_count + 1
    }
  }

  if (tmp_missing_block_count > 0) {cli::cli_alert_danger("{tmp_missing_block_count} grammar error{?s} found."); stop0("grammar")}

  if (verbose) cli::cli_progress_done()

  # prerun block
  Rmodobj$prerun$str       = Rmodobj[["file"]][["str_blocks"]][["prerun"]] |> null2empty()
  if (length(Rmodobj$prerun$str) > 0) {
    if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Running prerun block ...",
                                        msg_done = "'prerun' block run.",
                                        msg_failed = "Running prerun block failed.")
    eval(parse(text = Rmodobj$prerun$str), envir = envir)
    if (verbose) cli::cli_progress_done()
  }

  # store run block
  Rmodobj$run$str           = Rmodobj[["file"]][["str_blocks"]][["run"]] |> null2empty()

  # option --------------------------------------------------------------------

  # parse option block (if exists)
  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Parsing and setting options ...",
                                      msg_done = "Options successfully set.",
                                      msg_failed = "Setting options failed.")

  tmp_options = Rmodobj[["file"]][["str_blocks"]][["option"]]

  parsed_options = Rparsecheck(tmp_options,
                               orig_info = orig_info,
                               block = "option"
                              )

  # do additional check
  validopscheck(parsed_options, orig_info, validops = c("="), block = "option")

  # note: no pre-processor available in option block
  Rmodobj$option$str      = parsed_options |> lapply(deparse0) |> unlist() |> strrepl("\\bF\\b", "FALSE") |> strrepl("\\bT\\b", "TRUE")

  tmp_split_opts           = split_opts(Rmodobj[["option"]][["str"]], option_default) # option declared in Rmod file
  Rmodobj$option$fopts    = tmp_split_opts[["fopts"]]
  tmp_invalid              = tmp_split_opts[["invalid"]]

  if (verbose && (length(tmp_invalid) > 0)) {
    cli::cli_alert_info("Info: The following invalid option{?s} {?is/are} ignored: {fmtlin(tmp_invalid)}")
  }

  # option: annotate
  if ((missing(annotate)) && !is.null(Rmodobj$option$fopts$annotate)) annotate = Rmodobj$option$fopts$annotate
  if ((missing(annotate)) && is.null(Rmodobj$option$fopts$annotate)) annotate = option_default$annotate
  if (!is.null(Rmodobj$option$fopts$annotate) && (annotate != Rmodobj$option$fopts$annotate) && verbose) cli::cli_alert_info("Option 'annotate' overridden with '{annotate}'.")
  check.arg(annotate, option_choices$annotate)

  # option: deriv_type
  if ((missing(deriv_type)) && !is.null(Rmodobj$option$fopts$deriv_type)) deriv_type = Rmodobj$option$fopts$deriv_type
  if ((missing(deriv_type)) && is.null(Rmodobj$option$fopts$deriv_type)) deriv_type = option_default$deriv_type
  if (!is.null(Rmodobj$option$fopts$deriv_type) && (deriv_type != Rmodobj$option$fopts$deriv_type) && verbose) cli::cli_alert_info("Option 'deriv_type' overridden with '{deriv_type}'.")
  check.arg(deriv_type, option_choices$deriv_type)

  # option: deriv_type_calib
  if ((missing(deriv_type_calib)) && !is.null(Rmodobj$option$fopts$deriv_type_calib)) deriv_type_calib = Rmodobj$option$fopts$deriv_type_calib
  if ((missing(deriv_type_calib)) && is.null(Rmodobj$option$fopts$deriv_type_calib)) deriv_type_calib = option_default$deriv_type_calib
  if (!is.null(Rmodobj$option$fopts$deriv_type_calib) && (deriv_type_calib != Rmodobj$option$fopts$deriv_type_calib) && verbose) cli::cli_alert_info("Option 'deriv_type_calib' overridden with '{deriv_type_calib}'.")
  check.arg(deriv_type_calib, option_choices$deriv_type_calib)

  # option: calib_blocks
  if (!requireNamespace("clue", quietly = TRUE) || !requireNamespace("igraph", quietly = TRUE)) {
    calib_blocks = FALSE
    cli::cli_alert_warning("Partitioning the calibration system requires the 'clue' and the 'igraph' packages.")
  } else {
    if ((missing(calib_blocks)) && !is.null(Rmodobj$option$fopts$calib_blocks)) calib_blocks = Rmodobj$option$fopts$calib_blocks
    if ((missing(calib_blocks)) && is.null(Rmodobj$option$fopts$calib_blocks)) calib_blocks = option_default$calib_blocks
    if (!is.null(Rmodobj$option$fopts$calib_blocks) && (calib_blocks != Rmodobj$option$fopts$calib_blocks) && verbose) cli::cli_alert_info("Option 'calib_blocks' overridden with '{calib_blocks}'.")
    check.arg(calib_blocks, option_choices$calib_blocks)
  }
  # option: calib_elim_explicit
  if ((missing(calib_elim_explicit)) && !is.null(Rmodobj$option$fopts$calib_elim_explicit)) calib_elim_explicit = Rmodobj$option$fopts$calib_elim_explicit
  if ((missing(calib_elim_explicit)) && is.null(Rmodobj$option$fopts$calib_elim_explicit)) calib_elim_explicit = option_default$calib_elim_explicit
  if (!is.null(Rmodobj$option$fopts$calib_elim_explicit) && (calib_elim_explicit != Rmodobj$option$fopts$calib_elim_explicit) && verbose) cli::cli_alert_info("Option 'calib_elim_explicit' overridden with '{calib_elim_explicit}'.")
  check.arg(calib_elim_explicit, option_choices$calib_elim_explicit)

  # option: use_cache
  if (!requireNamespace("rappdirs", quietly = TRUE)) {
    use_cache = FALSE
    cli::cli_alert_warning("Caching requires the 'rappdirs' package.")
  } else {
    if (!is.null(getOption("Rmod_no_cache")) && getOption("Rmod_no_cache")) option_default$use_cache = FALSE
    if ((missing(use_cache)) && !is.null(Rmodobj$option$fopts$use_cache)) use_cache = Rmodobj$option$fopts$use_cache
    if ((missing(use_cache)) && is.null(Rmodobj$option$fopts$use_cache)) use_cache = option_default$use_cache
    if (!is.null(Rmodobj$option$fopts$use_cache) && (use_cache != Rmodobj$option$fopts$use_cache) && verbose) cli::cli_alert_info("Option 'use_cache' overridden with '{use_cache}'.")
    check.arg(use_cache, option_choices$use_cache)
  }

  # option: block_masked
  if ((missing(block_masked)) && !is.null(Rmodobj$option$fopts$block_masked)) block_masked = Rmodobj$option$fopts$block_masked
  if ((missing(block_masked)) && is.null(Rmodobj$option$fopts$block_masked)) block_masked = option_default$block_masked
  if (!is.null(Rmodobj$option$fopts$block_masked) && (block_masked != Rmodobj$option$fopts$block_masked) && verbose) cli::cli_alert_info("Option 'block_masked' overridden with '{block_masked}'.")
  check.arg(block_masked, option_choices$block_masked)

  use.ad       = (deriv_type == "AD")
  use.ad.calib = (deriv_type_calib == "AD")

  Rmodobj$option$use.ad           = use.ad
  Rmodobj$option$use.ad.calib     = use.ad.calib
  Rmodobj$option$use_interm_terms = (deriv_type == "Deriv")
  Rmodobj$option$annotate         = annotate
  Rmodobj$option$calib_blocks     = calib_blocks
  Rmodobj$option$calib_elim_explicit = calib_elim_explicit
  Rmodobj$option$use_cache        = use_cache
  Rmodobj$option$block_masked     = block_masked

  if (verbose) cli::cli_progress_done()

  # cache ----------------------------------------------------------------------

  # load cache
  if (use_cache) {
    cache_done_text = "init_cache_done_text" # nolint
    if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Checking cache ...",
                                        msg_done = "{cache_done_text}",
                                        msg_failed = "Checking cache failed.")
    cache_path = rappdirs::user_cache_dir(appname = "Rmod")
    cache_file_name = cache_filename()
    cache_file = file.path(cache_path, cache_file_name)
    cache_file_norm = normalizePath(cache_file, winslash = "/", mustWork = FALSE)
    if (!dir.exists(cache_path)) dir.create(cache_path, recursive = TRUE)
    if (!file.exists(cache_file)) {
      assign(".cache_Deriv", new.env(parent = envir), envir = envir)
      if (verbose) cache_done_text = paste0("New cache file created in ", cache_file_norm, ".")
    } else {
      tmp_cache = readRDS(cache_file)
      if (is.null(tmp_cache)) {
        assign(".cache_Deriv", new.env(parent = envir), envir = envir)
      } else {
        parent.env(tmp_cache) = envir
        envir[[".cache_Deriv"]] = tmp_cache
      }
      if (verbose) cache_done_text = paste0("Cache loaded from ", cache_file_norm, " [", length(tmp_cache), " entries / ",
                                            format(round(file.info(cache_file)$size / 1024^2, digits = 1), nsmall = 1), " MiB]")
    }
    cache_Deriv = envir[[".cache_Deriv"]]
    if (verbose) cli::cli_progress_done()
    old_cache = old_cache_files(cache_path, cache_file_name)
    if (length(old_cache) > 0 && verbose) {
      cache_path_norm = normalizePath(cache_path, winslash = "/", mustWork = FALSE) # nolint
      n_old_cache     = length(old_cache) # nolint
      cli::cli_alert_info(paste0("Info: Found {n_old_cache} outdated cache file{?s} in {cache_path_norm}. ",
                                 "Use 'clear_cache(old_only = TRUE)' to remove {cli::qty(n_old_cache)}{?it/them}."))
    }
  } else {
    if (verbose) cli::cli_alert_info("Cache deactivated.")
    cache_Deriv = NULL
  }

  # pre-processor --------------------------------------------------------------

  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Running pre-processor ...",
                                      msg_done = "Pre-processor successfully run.",
                                      msg_failed = "Pre-processor failed.")

  # expand @IF and @FOR
  for (block in setdiff(block_names, c("prerun", "run", "option", "preproc"))) {
    Rmodobj[[block]][["str"]] = Rmodobj[["file"]][["str_blocks"]][[block]] |>
      null2empty() |>
      preproc_sugar() |>
      preproc_if(keyword = block, envir = envir) |>
      preproc_for(keyword = block)
  }

  Rmodobj[["preproc"]][["str"]] = Rmodobj[["file"]][["str_blocks"]][["preproc"]] |>
    null2empty()

  # macrofunc in func block
  temp_func_macrofunc      = macrofunc(Rmodobj[["func"]][["str"]])
  temp_preproc_loop        = attr(temp_func_macrofunc, "preproc"); attributes(temp_func_macrofunc) = NULL
  Rmodobj$func$str         = temp_func_macrofunc

  # macrofunc in calib block
  Rmodobj$calib$str        = macrofunc(Rmodobj[["calib"]][["str"]])

  # macrofunc in model block
  Rmodobj$model$str        = macrofunc(Rmodobj[["model"]][["str"]])

  # parse preproc section ("aliasing")
  temp_preproc_loop         = split_loopctrl(c(Rmodobj[["preproc"]][["str"]] |> cleanBlock(), temp_preproc_loop)) # hand-written preprocs have precedence over automatically generated ones
  Rmodobj$preproc$loop_str  = temp_preproc_loop[["lhs"]] |> equalsignchk(orig_info = orig_info, noparse = TRUE, errortype = "preproc", block = "preproc")
  Rmodobj$preproc$loopctrl  = loopctrl2list(temp_preproc_loop[["rhs"]], orig_info = orig_info, block = "preproc")
  Rmodobj$preproc$str       = unrollmodel(Rmodobj$preproc$loop_str, Rmodobj$preproc$loopctrl, wordonly = FALSE) |> evalbrackets()
  Rmodobj$preproc$repl      = data.frame("pattern" = getlhs(Rmodobj$preproc$str), "repl" = getrhs(Rmodobj$preproc$str))
  Rmodobj$preproc$repl$pattern = strrepl(Rmodobj$preproc$repl$pattern, "\\\\", "") # as preprocrepl uses fixed = TRUE
  Rmodobj$preproc$repl$repl    = strrepl(Rmodobj$preproc$repl$repl, "\\\\", "")
  Rmodobj$preproc$repl[, 2] = Rmodobj$preproc$repl[, 2] |> preprocrepl(Rmodobj$preproc$repl) # apply preproc to itself -> order of preprocs does not matter

  # apply aliasing to model and calib blocks
  Rmodobj$calib$str        = Rmodobj[["calib"]][["str"]] |> preprocrepl(Rmodobj$preproc$repl)
  Rmodobj$model$str        = Rmodobj[["model"]][["str"]] |> preprocrepl(Rmodobj$preproc$repl)

  if (verbose) cli::cli_progress_done()

  if (preproc_only) {
    return(list("model" = Rmodobj[["model"]][["str"]],
                "func"  = Rmodobj[["func"]][["str"]],
                "calib" = Rmodobj[["calib"]][["str"]]))
  }

  # dimensions -----------------------------------------------------------------

  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Checking model dimensions ...",
                                      msg_done = "Dimension check passed.",
                                      msg_failed = "Dimension check failed.")

  parsed_dims = Rparsecheck(Rmodobj[["dim"]][["str"]],
                            orig_info = orig_info,
                            block = "dim"
                           )

  validopscheck(parsed_dims, orig_info, validops = c("=", ":"), block = "dim")
  Rmodobj$dim$str      = parsed_dims |> lapply(deparse0) |> unlist() |> init_dim(verbose = verbose) |>
                              equalsignchk(orig_info = orig_info, errortype = "grammar", block = "dim")
  Rmodobj$model$dim    = data.frame("name" = getlhs(Rmodobj$dim$str),
                                       "value" = getrhs(Rmodobj$dim$str) |> getrhs(":") |> as.integer())

  tmp_chk = which(is.na(Rmodobj$model$dim$value))
  if (length(tmp_chk) > 0) {
    for (i in tmp_chk) Rmoderr(Rmodobj$dim$str[i],
                               "invalid dimension definition",
                               orig_info = orig_info,
                               errortype = "syntax")
    stop0("syntax")
  }; rm("tmp_chk")

  # check dim
  temp_dims_check = !strdet(Rmodobj$model$dim[, "name"], "^[a-z]+$")
  if (sum(temp_dims_check) > 0) {
    for (i in which(temp_dims_check)) {
      Rmoderr(Rmodobj$model$dim[i, "name"], "indices must only consist of small letters", orig_info = orig_info, show = "line", errortype = "grammar")
    }
    stop0("grammar")
  }

  Rmodobj$model$dim       = Rmodobj$model$dim |> sortdf()
  Rmodobj$model$tend      = Rmodobj$model$dim[which(Rmodobj$model$dim[, "name"] == "tt"), "value"]

  if (verbose) cli::cli_progress_done()

  # func -----------------------------------------------------------------------

  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Parsing model equations ...",
                                      msg_done = "Model equations successfully parsed.",
                                      msg_failed = "Parsing model equations failed.")

  parsed_func = Rparsecheck(Rmodobj[["func"]][["str"]],
                            orig_info = orig_info,
                            block = "func"
                           )

  Rmodobj$func$str = parsed_func |> lapply(deparse0) |> unlist() |>
    equalsignchk(orig_info = orig_info, errortype = "grammar", block = "func") |>
    reduce_check_func(orig_info = orig_info)

  distr_argchk(Rmodobj[["func"]][["str"]], orig_info = orig_info, block = "func")

  # collect definitions
  Rmodobj$func$names        = getlhs(Rmodobj[["func"]][["str"]])

  tmp_chk = !sapply(getrhs(Rmodobj[["func"]][["str"]]),
                    function(x) {
                      y = strextr0(x, "^[a-z]*\\b")
                      !is.na(y) && (y %in% c("function", "partial"))
                    })

  if (any(tmp_chk)) {
    for (tmp_err in which(tmp_chk)) {
      tmp_nn   = min(nchar(Rmodobj[["func"]][["names"]][tmp_err]) + 10, nchar(Rmodobj[["func"]][["str"]][tmp_err]))
      tmp_code = substr(Rmodobj[["func"]][["str"]][tmp_err], 0, tmp_nn)

      Rmoderr(str_code = tmp_code,
              str_err = "no valid function definition found",
              orig_info = orig_info,
              errortype = "syntax")
    }
    cli::cli_alert_danger("{sum(tmp_chk)} syntax error{?s} found in 'func' block."); stop0("syntax")
  }; rm("tmp_chk")

  Rmodobj$func$callnames    = addfuncargbracket(Rmodobj[["func"]][["str"]])

  int_func_f    = int_func_formals(Rmodobj[["func"]][["str"]])
  all_func_sigs = c(func_sigs(int_func_f), Rmod_builtin_sigs[setdiff(names(Rmod_builtin_sigs), names(int_func_f))])
  func_argchk(Rmodobj[["func"]][["str"]], sigs = all_func_sigs, orig_info = orig_info, block = "func")
  tmp_int_func  = int_lower_block(Rmodobj[["func"]][["str"]], int_func_f, orig_info = orig_info, block = "func")
  Rmodobj$func$str = func_normalize(tmp_int_func[["str"]], sigs = all_func_sigs)
  int_targets   = tmp_int_func[["targets"]]

  # calib ----------------------------------------------------------------------

  parsed_calib = Rparsecheck(Rmodobj[["calib"]][["str"]],
                             orig_info = orig_info,
                             block = "calib"
  )

  validopscheck(parsed_calib, orig_info, validops = allowed_ops("extend"), block = "calib")

  Rmodobj$calib$str      = parsed_calib |> lapply(deparse_niceops) |> unlist()

  distr_argchk(Rmodobj[["calib"]][["str"]], orig_info = orig_info, block = "calib")
  func_argchk(Rmodobj[["calib"]][["str"]], sigs = all_func_sigs, orig_info = orig_info, block = "calib")

  # intermediate terms are inserted before loop controls are applied (as in the model block)
  Rmodobj$aux$auxtable_calib = getauxtable(Rmodobj[["calib"]][["str"]]) |> auxtablechk(orig_info = orig_info, block = "calib")
  Rmodobj$calib$str          = auxrepl(Rmodobj[["calib"]][["str"]], Rmodobj[["aux"]][["auxtable_calib"]])

  temp_calib_loop        = split_loopctrl(Rmodobj[["calib"]][["str"]], block = "calib")
  temp_calib_loop$lhs    = temp_calib_loop[["lhs"]] |> expand_reduce(Rmodobj[["model"]][["dim"]], orig_info = orig_info, block = "calib", verbose = verbose)
  tmp_int_calib          = int_lower_block(temp_calib_loop[["lhs"]], int_func_f, orig_info = orig_info, block = "calib")
  temp_calib_loop$lhs    = tmp_int_calib[["str"]]
  int_targets            = unique(c(int_targets, tmp_int_calib[["targets"]]))
  Rmodobj$calib$loop_str = temp_calib_loop[["lhs"]] |> equalsignchk(orig_info = orig_info, zero_allowed = TRUE, errortype = "grammar", block = "calib")
  Rmodobj$calib$loopctrl = loopctrl2list(temp_calib_loop[["rhs"]], orig_info = orig_info, block = "calib")

  tmp_indices = extract_ind(Rmodobj$calib$loop_str)
  Rmodobj$calib$loopctrl = insert_default_dims(Rmodobj$calib$loopctrl, tmp_indices, Rmodobj$model$dim)

  Rmodobj$calib$str      = unrollmodel(Rmodobj[["calib"]][["loop_str"]], Rmodobj[["calib"]][["loopctrl"]])
  Rmodobj$calib$str      = func_normalize(Rmodobj[["calib"]][["str"]], sigs = all_func_sigs)

  temp_paramsdecl          = split_calib_decl(Rmodobj[["calib"]][["str"]])
  Rmodobj$calib$const      = temp_paramsdecl$constvaluedecl[, 2]
  Rmodobj$calib$value      = c(temp_paramsdecl$constvaluedecl[, 2], temp_paramsdecl$valuedecl[, 2], temp_paramsdecl$implicitvaldecl[, 2])
  Rmodobj$calib$target     = c(temp_paramsdecl$implicitdecl[, 2], temp_paramsdecl$explicitdecl[, 2]) |> eq_bring2lhs()
  if (length(Rmodobj$calib$target) > 0) names(Rmodobj$calib$target) = c(temp_paramsdecl$implicitdecl[, 1], temp_paramsdecl$explicitdecl[, 1])
  Rmodobj$calib$promised   = temp_paramsdecl$promiseddecl[, 2]
  Rmodobj$calib$constdf    = temp_paramsdecl$constdf
  Rmodobj$calib$implicitvaldecl = temp_paramsdecl$implicitvaldecl[, 2]

  if (nrow(Rmodobj$calib$constdf) > 0) Rmodobj$func$str = Rmodobj[["func"]][["str"]] |> rmifbranch(Rmodobj[["calib"]][["constdf"]])

  int_wrapper_names = if (length(int_targets) > 0) Rmod_int_prefix %+% int_targets else character(0)

  funchk(Rmodobj$calib$target,
         ignore = c(allowed_ops("base"), allowed_funcs(), "if", "else", Rmodobj$func$names, int_wrapper_names),
         orig_info = orig_info,
         block = "calib",
         errortype = "syntax")

  # model ----------------------------------------------------------------------

  parsed_model = Rparsecheck(Rmodobj[["model"]][["str"]],
                             orig_info = orig_info,
                             block = "model"
  )

  if (is.null(parsed_model)) {
    cli::cli_alert_danger("The model block must not be empty."); stop0("logic")
  }

  validopscheck(parsed_model, orig_info, validops = allowed_ops("extend"), block = "model")
  Rmodobj$model$str      = parsed_model |> lapply(deparse_niceops) |> unlist()

  distr_argchk(Rmodobj[["model"]][["str"]], orig_info = orig_info, block = "model")
  func_argchk(Rmodobj[["model"]][["str"]], sigs = all_func_sigs, orig_info = orig_info, block = "model")
  Rmodobj$aux$auxtable   = getauxtable(Rmodobj[["model"]][["str"]]) |> auxtablechk(orig_info = orig_info, block = "model")
  Rmodobj$model$str      = auxrepl(Rmodobj[["model"]][["str"]], Rmodobj[["aux"]][["auxtable"]])

  temp_vardecl                = split_model_decl(Rmodobj[["model"]][["str"]], orig_info)
  Rmodobj$vars$names          = temp_vardecl[["vars"]]
  Rmodobj$vars$names_unsorted = temp_vardecl[["vars_unsorted"]]
  Rmodobj$predets$names       = temp_vardecl[["predets"]]
  Rmodobj$vars$bounds_raw     = temp_vardecl[["bounds"]]
  Rmodobj$model$str           = temp_vardecl[["rhs"]]

  tmp_ifelse_check = !sapply(Rmodobj[["model"]][["str"]], ifelse_match_count)
  if (any(tmp_ifelse_check)) {
    for (tmp_err in Rmodobj[["model"]][["str"]][tmp_ifelse_check]) Rmoderr(str_code = tmp_err,
                                            str_err = "'if'/'else' do not match",
                                            orig_info = orig_info,
                                            errortype = "syntax",
                                            hint = "Is there an 'else' missing?")
    cli::cli_alert_danger("{sum(tmp_ifelse_check)} syntax error{?s} found in 'model' block."); stop0("syntax")
  }

  temp_aux_loop           = split_loopctrl(Rmodobj[["model"]][["str"]])
  temp_aux_loop$lhs       = temp_aux_loop[["lhs"]] |> expand_reduce(Rmodobj[["model"]][["dim"]], orig_info = orig_info, block = "model", verbose = verbose)
  tmp_int_model           = int_lower_block(temp_aux_loop[["lhs"]], int_func_f, orig_info = orig_info, block = "model")
  temp_aux_loop$lhs       = tmp_int_model[["str"]]
  int_targets             = unique(c(int_targets, tmp_int_model[["targets"]]))
  int_wrapper_names       = if (length(int_targets) > 0) Rmod_int_prefix %+% int_targets else character(0)

  validopscheck(parse(text = temp_aux_loop[["lhs"]]), orig_info, validops = allowed_ops("compare"), block = "model")
  temp_aux_loop[["lhs"]] = temp_aux_loop[["lhs"]] |> equalsignchk(orig_info = orig_info, errortype = "grammar", block = "model") |> eq_bring2lhs()

  if (any({tmp_zero = strdet(Rmodobj[["vars"]][["names"]], ".*0$")})) {
    tmp_zero_names = paste(Rmodobj[["vars"]][["names"]][tmp_zero], sep = ",")
    stoperr("syntax", "Illegal 0 suffix for the following variable name{?s}: {fmtlin(tmp_zero_names)}")
  }

  if (any({tmp_zero = strdet(temp_aux_loop[["lhs"]], ".*0\\[[a-z\\+\\-,\\s]*tt")})) {
    tmp_zero_names = unlist(strextr(temp_aux_loop[["lhs"]], "[A-Za-z][A-Za-z0-9]*0\\[[a-z\\+\\-,\\s]*tt"))
    for (tmp_err in tmp_zero_names) Rmoderr(str_code = tmp_err,
                                            str_err = "Variables ending with 0 must not be time-indexed",
                                            orig_info = orig_info,
                                            errortype = "syntax")
    cli::cli_alert_danger("{length(tmp_zero_names)} syntax error{?s} found in 'model' block."); stop0("syntax")
  }

  if (nrow(Rmodobj[["calib"]][["constdf"]]) > 0) temp_aux_loop[["lhs"]] = temp_aux_loop[["lhs"]] |> rmifbranch(Rmodobj[["calib"]][["constdf"]])

  Rmodobj$model$loop_str   = temp_aux_loop[["lhs"]]
  Rmodobj$model$loopctrl   = loopctrl2list(temp_aux_loop[["rhs"]], orig_info = orig_info, block = "model")

  tmp_indices = extract_ind(Rmodobj$model$loop_str)
  Rmodobj$model$loopctrl = insert_default_dims(Rmodobj$model$loopctrl, tmp_indices, Rmodobj$model$dim)

  funchk(Rmodobj$model$loop_str,
         ignore = c(allowed_ops("base"), allowed_funcs(), "if", "else", Rmodobj$func$names, int_wrapper_names),
         orig_info = orig_info,
         block = "model",
         errortype = "syntax")

  Rmodobj$model$loop_str   = func_normalize(Rmodobj[["model"]][["loop_str"]], sigs = all_func_sigs)
  Rmodobj$model$str        = unrollmodel(Rmodobj[["model"]][["loop_str"]], Rmodobj[["model"]][["loopctrl"]])

  if (verbose) cli::cli_progress_done()

  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Generating steady state model equation system ...",
                                      msg_done = "Steady state model equation system generated.",
                                      msg_failed = "Generating steady state model equation system failed.")

  # generate steady state model equations
  Rmodobj$model$ss_str      = unrollmodel(ceq_model(Rmodobj[["model"]][["loop_str"]], "ss") |> eq_simplify(), Rmodobj[["model"]][["loopctrl"]]) # simplify looped model before unrolling (more efficient as eq_simplify is expensive)
  Rmodobj$vars$ss_namecode  = getnamecode(Rmodobj[["vars"]][["names"]], Rmodobj[["model"]][["ss_str"]])
  Rmodobj$predets$namecode  = getnamecode(Rmodobj[["predets"]][["names"]], Rmodobj[["model"]][["ss_str"]]) # this implies redundant workload as already done as part of previous line, fix at some point
  Rmodobj$predets$npredet   = if (is.null(nrow(Rmodobj[["predets"]][["namecode"]]))) 0L else nrow(Rmodobj[["predets"]][["namecode"]])

  Rmodobj$vars$bounds       = unrollbounds(Rmodobj$vars$bounds_raw, Rmodobj$vars$ss_namecode)

  if (verbose) cli::cli_progress_done()

  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Analyzing variables and parameters ...",
                                      msg_done = "Variables and parameters analyzed.",
                                      msg_failed = "Analyzing variables and parameters failed.")

  # collect attributes of variables and parameters
  tmp_names  = getnames(Rmodobj[["model"]][["loop_str"]], include_index = FALSE)
  tmp_params = tmp_names[tmp_names[, "type"] == "symbol", "name"]
  tmp_funcs  = tmp_names[tmp_names[, "type"] == "call", "name"]

  tmp_args   = getfuncparams(Rmodobj[["func"]][["str"]])
  tmp_params = c(tmp_params, tmp_args[tmp_args[, "type"] == "symbol", "name"])
  tmp_funcs  = c(tmp_funcs, tmp_args[tmp_args[, "type"] == "call", "name"])

  tmp_both = intersect(tmp_params, tmp_funcs)

  if (length(tmp_both) != 0) {
    stoperr("logic", "The following names are used as variable{?s} and function{?s} in 'model': {fmtlin(tmp_both)}")
  }

  Rmodobj$params$names = tmp_params |>
    setdiff(Rmodobj[["vars"]][["names"]]) |>
    setdiff(Rmodobj[["vars"]][["names"]] %+% "0") |>
    setdiff("tt") |> # could store info whether tt occurs outside of index at this point
    sortN()

  tmp_funcs = tmp_funcs |>
    setdiff(c(Rmodobj[["func"]][["names"]], int_wrapper_names)) |>
    rmallowednames()

  if (length(tmp_funcs) != 0) {
    stoperr("grammar", "The following function{?s} {?is/are} used but not defined: {fmtlin(tmp_funcs)}")
  }

  bad_named = extract_named_arg_calls(c(Rmodobj[["func"]][["str"]], Rmodobj[["model"]][["loop_str"]]), ignore = names(Rmod_distr_sigs))
  if (length(bad_named) > 0) {
    cli::cli_alert_warning("Warning: Named arguments in {fmtlin(bad_named)} cannot be translated to C++ (compilation with 'cpp = TRUE' will fail).")
  }

  if (length(int_targets) > 0) {
    int_wrapper_str  = vapply(int_targets, function(fn) int_wrapper_def(fn, int_func_f[[fn]]), character(1), USE.NAMES = FALSE)
    all_addparamargs = addparamargs(c(Rmodobj[["func"]][["str"]], int_wrapper_str), Rmodobj[["params"]][["names"]])
    Rmodobj$func$addparamargs = all_addparamargs[Rmodobj[["func"]][["names"]]]

    int_part = int_resolve_partials(Rmodobj[["func"]][["str"]], int_targets, int_func_f, all_addparamargs,
                                    cache.exp = Rmodobj[["option"]][["use_interm_terms"]])
    int_targets       = int_part[["targets"]]
    int_func_f        = int_part[["formals"]]
    all_addparamargs  = int_part[["addparamargs"]]
    int_wrapper_names = Rmod_int_prefix %+% int_targets
    int_wrapper_str   = vapply(int_targets, function(fn) int_wrapper_def(fn, int_func_f[[fn]]), character(1), USE.NAMES = FALSE)

    full_func_in = c(int_part[["df_str"]], int_wrapper_str, Rmodobj[["func"]][["str"]])
    Rmodobj$func$full_str = gendeffull(list("str" = full_func_in, "addparamargs" = all_addparamargs[getlhs(full_func_in)]))

    Rmodobj$integrate = list(
      targets         = int_targets,
      cpp_targets     = int_targets,
      formals         = int_func_f,
      wrapper_names   = int_wrapper_names,
      wrapper_str     = int_wrapper_str,
      deriv_names     = int_part[["df_names"]],
      deriv_str       = int_part[["df_str"]],
      deriv_cpp_names = int_part[["df_names"]],
      deriv_cpp_str   = int_part[["df_str"]],
      addparamargs    = all_addparamargs,
      internal_funcs  = c(".Rmod_integrate", int_part[["df_names"]], int_wrapper_names)
    )
  } else {
    Rmodobj$func$addparamargs = addparamargs(Rmodobj[["func"]][["str"]], Rmodobj[["params"]][["names"]])
    Rmodobj$func$full_str     = gendeffull(Rmodobj[["func"]])
    Rmodobj$integrate         = NULL
  }

  Rmodobj$vars$attrib       = getattrib(Rmodobj[["vars"]][["names"]], Rmodobj[["model"]][["loop_str"]])
  Rmodobj$params$attrib     = getattrib(Rmodobj[["params"]][["names"]], Rmodobj[["model"]][["loop_str"]])

  tmp_no_time_index_tt = Rmodobj$vars$attrib[which(unlist(lapply(Rmodobj$vars$attrib[, "index"], function(x) !any(strdet(x, "tt\\]$"))))), "name"]

  if (length(tmp_no_time_index_tt) != 0) {
    stoperr("logic", "The following declared variable{?s} {?does/do} not occur with time index [tt] in 'model': {fmtlin(tmp_no_time_index_tt)}")
  }

  # check if used indices are defined
  dim_check(rbind(Rmodobj[["vars"]][["attrib"]], Rmodobj[["params"]][["attrib"]]), Rmodobj[["model"]][["dim"]]) |> dim_error(orig_info)

  Rmodobj$vars$pelems         = Rmodobj[["vars"]][["attrib"]] |> getpelems(Rmodobj[["model"]][["dim"]])
  Rmodobj$params$pelems       = Rmodobj[["params"]][["attrib"]] |> getpelems(Rmodobj[["model"]][["dim"]])

  Rmodobj$model$is_dynamic    = (length(setdiff(unique(unlist(Rmodobj[["vars"]][["attrib"]][["leadslags"]])), 0)) > 0)
  Rmodobj$model$is_multidim   = any(Rmodobj$vars$attrib[, "dim"] > 1) || any(Rmodobj$params$attrib[, "dim"] > 1)
  Rmodobj$vars$namecode       = getnamecode(Rmodobj[["vars"]][["names"]], Rmodobj[["model"]][["str"]], dynindex_create = TRUE, dynindex_predets = Rmodobj[["predets"]][["names"]])
  Rmodobj$params$namecode     = getnamecode(Rmodobj[["params"]][["names"]], Rmodobj[["model"]][["str"]])

  if (!is.null(Rmodobj[["params"]][["namecode"]]) && (nrow(Rmodobj[["params"]][["namecode"]]) > 0)) {
    tmp_timedep = strdet(Rmodobj[["params"]][["namecode"]][["name"]], "\\btt\\b")
    Rmodobj$params$timedep    = unique(Rmodobj[["params"]][["namecode"]][["ss_name"]][tmp_timedep])
    Rmodobj$params$timedep0   = unique(Rmodobj[["params"]][["namecode"]][["calib_name"]][tmp_timedep])
    Rmodobj$params$nontimedep = unique(Rmodobj[["params"]][["namecode"]][["ss_name"]][!tmp_timedep])
  }

  Rmodobj$vars$names_unrolled = unrollvars(Rmodobj[["vars"]][["names"]], Rmodobj[["model"]][["str"]])

  # check that all declared variable instances occur and no variable/parameter index is out of bounds
  dim_coverage_check(
    vars_pelems   = Rmodobj[["vars"]][["pelems"]],
    vars_actual   = Rmodobj[["vars"]][["names_unrolled"]][, "ss_name"],
    params_pelems = Rmodobj[["params"]][["pelems"]],
    params_actual = if (!is.null(Rmodobj[["params"]][["namecode"]])) Rmodobj[["params"]][["namecode"]][, "name"] else character(0)
  ) |> dim_coverage_error(block = "model")

  Rmodobj$vars$names_unsorted_unrolled = unrollvars(Rmodobj[["vars"]][["names_unsorted"]], Rmodobj[["model"]][["str"]])
  Rmodobj$model$eq_names_unrolled = Rmodobj$vars$names_unsorted_unrolled$ss_name
  Rmodobj$vars$ss_equvar = sapply(Rmodobj[["vars"]][["names_unrolled"]][, "ss_name"], function(x) which(x == Rmodobj[["vars"]][["names_unsorted_unrolled"]][, "ss_name"]))

  if (any({tmp_blocked = Rmodobj[["params"]][["names"]] %in% c(allowed_funcs(), "if", "else")})) { # nolint
    stoperr("grammar", "The following name{?s} {?is/are} blocked: {fmtlin(Rmodobj[['params']][['names']][tmp_blocked])}")
  }
  # calib checks
  calibvarchk(Rmodobj[["calib"]][["loop_str"]],
              varnames  = c(Rmodobj[["vars"]][["names"]], Rmodobj[["params"]][["attrib"]][["name"]][Rmodobj[["params"]][["attrib"]][["time"]]]),
              ignore    = strip_ind(Rmodobj[["aux"]][["auxtable_calib"]][["name"]]),
              orig_info = orig_info)
  if (!all(Rmodobj[["params"]][["names"]] %in% temp_paramsdecl[["params"]])) {
    stoperr("logic", "The following parameter{?s} {?is/are} used but not declared in 'calib': {fmtlin(setdiff(Rmodobj[['params']][['names']], temp_paramsdecl[['params']]))}")
    }
  # calib-only parameters: declared in 'calib' but not used in 'model' or 'func'
  # (declared names are stripped of a trailing 0, so recover the symbol names actually used in 'calib')
  tmp_calib_names = getnames(as.character(Rmodobj[["calib"]][["loop_str"]]), include_index = FALSE)
  tmp_calib_syms  = unique(tmp_calib_names[tmp_calib_names[, "type"] == "symbol", "name"])
  tmp_decl        = setdiff(temp_paramsdecl[["params"]], c(Rmodobj[["params"]][["names"]], Rmodobj[["vars"]][["names"]]))
  tmp_decl_sym    = ifelse(tmp_decl %in% tmp_calib_syms | !((tmp_decl %+% "0") %in% tmp_calib_syms), tmp_decl, tmp_decl %+% "0")

  # calib-only parameters are used if they are (indirectly) referenced by retained calibration targets
  tmp_used = Rmodobj[["params"]][["names"]]
  repeat {
    tmp_kept  = Rmodobj[["calib"]][["target"]][names(Rmodobj[["calib"]][["target"]]) %in% tmp_used]
    tmp_names = getnames(as.character(tmp_kept), include_index = FALSE)
    tmp_syms  = tmp_names[tmp_names[, "type"] == "symbol", "name"]
    tmp_new   = tmp_decl[(tmp_decl_sym %in% tmp_syms) & !(tmp_decl %in% tmp_used)]
    if (length(tmp_new) == 0) break
    tmp_used = c(tmp_used, tmp_new)
  }

  if (length({temp = setdiff(temp_paramsdecl[["params"]], tmp_used)}) > 0) {
    if (verbose) cli::cli_alert_info("Info: The following parameter{?s} {?is/are} declared but not used: {fmtlin(temp)}") # nolint
    Rmodobj$calib$target = Rmodobj$calib$target[!names(Rmodobj$calib$target) %in% temp]
  }

  # calib-only parameters that are created when the model is loaded (used ones and those with value declarations)
  tmp_value_syms = getlhs(Rmodobj[["calib"]][["value"]]) |> strip_ind()
  tmp_calib_only = (tmp_decl %in% tmp_used) | (tmp_decl_sym %in% tmp_value_syms)
  tmp_calib_only = tmp_calib_only & !(tmp_decl %in% temp_paramsdecl[["promiseddecl"]][, 1])

  Rmodobj$params$calib_only        = tmp_decl_sym[tmp_calib_only]
  tmp_calib_only_used              = tmp_decl_sym[tmp_calib_only & (tmp_decl %in% tmp_used)] # part of the calibration system
  if (length(Rmodobj[["params"]][["calib_only"]]) > 0) {
    Rmodobj$params$calib_only_attrib = getattrib(Rmodobj[["params"]][["calib_only"]], Rmodobj[["calib"]][["loop_str"]])
    dim_check(Rmodobj[["params"]][["calib_only_attrib"]], Rmodobj[["model"]][["dim"]]) |> dim_error(orig_info, block = "calib")
  }
  Rmodobj$params$calib_only_pelems = Rmodobj[["params"]][["calib_only_attrib"]] |> getpelems(Rmodobj[["model"]][["dim"]])
  if (verbose && (length(Rmodobj[["calib"]][["promised"]]) > 0)) cli::cli_alert_info("Info: The following parameter{?s} {?is/are} promised but not set: {fmtlin(Rmodobj[['calib']][['promised']])}")

  Rmodobj$vars$calib_equvar = sapply(Rmodobj[["vars"]][["names_unrolled"]][, "calib_name"], function(x) which(x == Rmodobj[["vars"]][["names_unsorted_unrolled"]][, "calib_name"]))
  if (nrow(temp_paramsdecl[["implicitdecl"]]) > 0) {
    temp_vec = seq_len(nrow(temp_paramsdecl[["implicitdecl"]])) + length(Rmodobj[["vars"]][["calib_equvar"]])
    names(temp_vec) = temp_paramsdecl[["implicitdecl"]][, 1]
    Rmodobj$vars$calib_equvar = c(Rmodobj[["vars"]][["calib_equvar"]], temp_vec)
  }
  if (nrow(temp_paramsdecl[["implicitvaldecl"]]) > 0) {
    temp_vec1 = temp_paramsdecl[["implicitvaldecl"]][, 1]
    temp_vec2 = getlhs(temp_paramsdecl[["implicitvaldecl"]][, 2])
    for (i in seq_len(nrow(temp_paramsdecl[["implicitvaldecl"]]))) names(Rmodobj[["vars"]][["calib_equvar"]])[which(names(Rmodobj[["vars"]][["calib_equvar"]]) == temp_vec2[i])] = temp_vec1[i]
  }

  # startguess -----------------------------------------------------------------

  parsed_startguess = Rparsecheck(Rmodobj[["startguess"]][["str"]],
                                  orig_info = orig_info,
                                  block = "startguess"
  )

  validopscheck(parsed_startguess, orig_info, validops = allowed_ops("extend"), block = "startguess")
  Rmodobj$startguess$str = parsed_startguess |> lapply(deparse_niceops) |> unlist()
  temp_startguess_loop        = split_loopctrl(Rmodobj[["startguess"]][["str"]], block = "startguess")
  temp_startguess_loop$lhs    = temp_startguess_loop[["lhs"]] |> expand_reduce(Rmodobj[["model"]][["dim"]], orig_info = orig_info, block = "startguess", verbose = verbose)
  Rmodobj$startguess$loop_str = temp_startguess_loop[["lhs"]] |> equalsignchk(orig_info = orig_info, errortype = "grammar", block = "startguess")
  Rmodobj$startguess$loopctrl = loopctrl2list(temp_startguess_loop[["rhs"]], orig_info = orig_info, block = "startguess")

  tmp_indices = extract_ind(Rmodobj$startguess$loop_str)
  Rmodobj$startguess$loopctrl = insert_default_dims(Rmodobj$startguess$loopctrl, tmp_indices, Rmodobj$model$dim)

  Rmodobj$startguess$str      = unrollmodel(Rmodobj[["startguess"]][["loop_str"]], Rmodobj[["startguess"]][["loopctrl"]])

  Rmodobj$calib$guess_str = Rmodobj[["startguess"]][["str"]] |> sortN()

  if (length(Rmodobj[["calib"]][["guess_str"]]) > 0) {
    tmp_guess_repl = data.frame("pattern" = getlhs(Rmodobj[["calib"]][["value"]]), "repl" = getrhs(Rmodobj[["calib"]][["value"]]))
    Rmodobj$calib$guess_str  = paste(getlhs(Rmodobj[["calib"]][["guess_str"]]),
                                       "=",
                                       getrhs(Rmodobj[["calib"]][["guess_str"]]) |> preprocrepl(tmp_guess_repl)) |> strrepl("\\s=\\s$", "")
  }
  Rmodobj$calib$guess_repl = data.frame("pattern" = getlhs(Rmodobj[["calib"]][["guess_str"]]), "repl" = getrhs(Rmodobj[["calib"]][["guess_str"]]))

  if (nrow(Rmodobj[["calib"]][["guess_repl"]]) > 0) {Rmodobj[["calib"]][["guess_repl"]][, "repl"] = Rmodobj[["calib"]][["guess_repl"]][, "repl"] |> preprocrepl(Rmodobj[["calib"]][["guess_repl"]])}
  Rmodobj$calib$guess_raw = data.frame("name" = getlhs(Rmodobj[["calib"]][["guess_str"]]) |> null2empty(),
                                          "value" = evalvec(getrhs(Rmodobj[["calib"]][["guess_str"]]) |> preprocrepl(Rmodobj[["calib"]][["guess_repl"]])) |> null2empty())

  if (verbose) cli::cli_progress_done()

  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Generating calibration information ...",
                                      msg_done = "Calibration information generated.",
                                      msg_failed = "Generating calibration information failed")

  # generate calibration system
  Rmodobj$model$calib_loop_str  = ceq_model(Rmodobj[["model"]][["loop_str"]], "calib") |> tt_replace() |> rmifbranch(Rmodobj[["calib"]][["constdf"]]) |> eq_simplify()
  Rmodobj$model$calib_str       = unrollmodel(Rmodobj[["model"]][["calib_loop_str"]], Rmodobj[["model"]][["loopctrl"]]) |> c(Rmodobj$calib$target |> eq_simplify())
  Rmodobj$vars$calib_namecode   = getnamecode(Rmodobj[["vars"]][["attrib"]][, "calib_name"], Rmodobj[["model"]][["calib_str"]])
  Rmodobj$params$calib_namecode = getnamecode(c(Rmodobj[["params"]][["attrib"]][, "calib_name"], tmp_calib_only_used), Rmodobj[["model"]][["calib_str"]])

  Rmodobj$calib$unknowns_raw      = Rmodobj[["vars"]][["calib_namecode"]][, "name"] |> c(Rmodobj[["params"]][["calib_namecode"]][, "name"]) |> setrm(c(getlhs(Rmodobj[["calib"]][["value"]]), Rmodobj[["calib"]][["promised"]])) |> unique() |> sortN()
  Rmodobj$calib$unknowns          = Rmodobj[["calib"]][["unknowns_raw"]] |> rennamecode(rbind(Rmodobj[["vars"]][["calib_namecode"]], Rmodobj[["params"]][["calib_namecode"]]))
  tmp_calib_eq_names_unrolled     = Rmodobj$vars$names_unsorted_unrolled$calib_name
  Rmodobj$calib$eq_names_unrolled = tmp_calib_eq_names_unrolled |> c(setdiff(Rmodobj$calib$unknowns_raw, tmp_calib_eq_names_unrolled))

  if (calib_elim_explicit) {
    Rmodobj[["model"]][["calib_str"]] = sapply(Rmodobj[["model"]][["calib_str"]], cancel_terms) |> unlist() |> unname()

    if (length(Rmodobj$calib$implicitvaldecl) > 0) {
      tmp_lhs = getlhs(Rmodobj[["calib"]][["implicitvaldecl"]])
      tmp_rhs = getrhs(Rmodobj[["calib"]][["implicitvaldecl"]])
      for (i in seq_along(tmp_lhs)) {
        Rmodobj[["model"]][["calib_str"]] = strrepl(Rmodobj[["model"]][["calib_str"]], "\\b" %+% tmp_lhs[i] %+% "\\b", eval(parse(text = tmp_rhs[i])) |> brack())
      }
    }

    tmp_calib_str = eliminate_explicit(Rmodobj[["model"]][["calib_str"]], Rmodobj[["calib"]][["unknowns"]])
    if (verbose && identical(tmp_calib_str, Rmodobj[["model"]][["calib_str"]])) {
      cli::cli_alert_info("Info: Elimination of explicit equations failed!")
    } else {
      Rmodobj[["model"]][["calib_str"]] = tmp_calib_str
    }
  }

  if (!is.null(Rmodobj[["integrate"]])) {
    tmp_full_def = list("names" = c(Rmodobj[["func"]][["names"]], Rmodobj[["integrate"]][["wrapper_names"]]),
                        "addparamargs" = Rmodobj[["integrate"]][["addparamargs"]][c(Rmodobj[["func"]][["names"]], Rmodobj[["integrate"]][["wrapper_names"]])])
    Rmodobj$model$calib_full_str = genmodelfull(Rmodobj[["model"]][["calib_str"]], tmp_full_def)
  } else {
    Rmodobj$model$calib_full_str = genmodelfull(Rmodobj[["model"]][["calib_str"]], Rmodobj[["func"]])
  }
  Rmodobj$model$allnames        = getallnames(Rmodobj)

  # add default starting guesses and drop unnecessary ones
  Rmodobj$calib$defaultguess    = setdiff(Rmodobj[["calib"]][["unknowns_raw"]], Rmodobj[["calib"]][["guess_raw"]][, "name"])
  Rmodobj$calib$droppedguess    = setdiff(Rmodobj[["calib"]][["guess_raw"]][, "name"], Rmodobj[["calib"]][["unknowns_raw"]])
  Rmodobj$calib$guess           = rbind(Rmodobj[["calib"]][["guess_raw"]], data.frame("name" = Rmodobj[["calib"]][["defaultguess"]], "value" = rep(defaultguess, length(Rmodobj[["calib"]][["defaultguess"]]))))
  Rmodobj$calib$guess           = Rmodobj[["calib"]][["guess"]][!(Rmodobj[["calib"]][["guess"]][, "name"] %in% Rmodobj[["calib"]][["droppedguess"]]), ] |> sortdf()

  if (verbose) cli::cli_progress_done()

  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Running consistency checks ...",
                                      msg_done = "Consistency checks successfully passed.",
                                      msg_failed = "Consistency checks failed.")

  # fall-back checks, ideally errors should be caught before to give a more useful error message
  if ({tmp_n_eq = length(Rmodobj[["model"]][["str"]])} != {tmp_n_vars = nrow(Rmodobj[["vars"]][["ss_namecode"]])}) stoperr("logic", "Unequal number of variables ({tmp_n_vars}) and model equations ({tmp_n_eq})!") # nolint
  if (any(Rmodobj[["vars"]][["attrib"]][, "dim"] == 0)) stoperr("logic", "Time index missing. A variable must not have 0 dimension: " %+% Rmodobj[["vars"]][["attrib"]][Rmodobj[["vars"]][["attrib"]][, "dim"] == 0, "name"])
  if (sum(!(Rmodobj[["predets"]][["names"]] %in% Rmodobj[["vars"]][["names"]])) > 0) stoperr("logic", "Predetermined variables not in list of variables!")
  if (sum(Rmodobj[["vars"]][["attrib"]][, "time"]) < nrow(Rmodobj[["vars"]][["attrib"]])) stoperr("logic", "Some variables are not time-dependent!")
  if ({tmp_n_unknowns = length(Rmodobj[["calib"]][["unknowns"]])} != {tmp_n_calib_eq = length(Rmodobj[["model"]][["calib_str"]])}) stoperr("logic", "Calibration system: unequal number of equations ({tmp_n_calib_eq}) and unknowns ({tmp_n_unknowns})!") # nolint
  if (!identical(Rmodobj[["calib"]][["guess"]][, "name"], Rmodobj[["calib"]][["unknowns_raw"]])) stoperr("logic", "Declared and derived unknowns in calibration system differ!")

  if ({temp_nguess = length(Rmodobj[["calib"]][["defaultguess"]])} > 0) {

    temp_nguess_show = attr(onlyshowfirst(Rmodobj[["calib"]][["defaultguess"]],
                                    getOption("width") - nchar(defaultguess_text) - nchar(temp_nguess) - 68), "last_item")
    if (!is.null(temp_nguess_show)) {
      temp_defaultguess    = Rmodobj[["calib"]][["defaultguess"]][seq_len(temp_nguess_show)]
      temp_defaultguesstxt = paste0(" ... only first ", temp_nguess_show, " shown")
    } else {
      temp_defaultguess    = Rmodobj[["calib"]][["defaultguess"]]
      temp_defaultguesstxt = ""
    }
    if (verbose) cli::cli_alert_info("Info: Using default starting guess of {defaultguess_text} for {fmtlin(temp_nguess)}{cli::qty(temp_nguess)} variable{?s}/parameter{?s}: {fmtlin(temp_defaultguess)}{temp_defaultguesstxt}")
  }

  if ((length(Rmodobj[["calib"]][["droppedguess"]]) > 0) && verbose) cli::cli_alert_info("Info: Dropping unnecessary starting guess{?es}: {fmtlin(Rmodobj[['calib']][['droppedguess']])}")
  temp = checkblockednames(Rmodobj[["model"]][["allnames"]], block_masked = block_masked)
  if (any(temp[["blocked"]])) {
    stoperr("grammar", "The following name{?s} {?is/are} blocked: {fmtlin(Rmodobj[['model']][['allnames']][temp[['blocked']]])}")
  }
  if (any(temp[["masked"]])) {cli::cli_alert_warning("Warning: The following name{?s} {?is/are} masked by {?an/} existing object{?s}: {fmtlin(Rmodobj[['model']][['allnames']][temp[['masked']]])}")}

  if (verbose) cli::cli_progress_done()

  if (skip_jac) return(invisible(Rmodobj))

  # store functions
  if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Generating static residual-jacobian functions ...",
                                  msg_done = "Static residual-jacobian functions generated.")

  Rmodobj$eval$init              = geninitfunc(Rmodobj)
  Rmodobj$eval$initscript        = geninitscript(Rmodobj)
  Rmodobj$eval$init_calib        = geninit_calib(Rmodobj)
  if (cpp) Rmodobj$eval$init_cpp = geninitfunc_cpp(Rmodobj)

  temp_resjacfunc_calib   = genresjacfunc_calib(Rmodobj, usetempterms = TRUE, use.ad = use.ad.calib, calib_blocks = calib_blocks, cache_Deriv = cache_Deriv)
  Rmodobj$eval$calib_func = temp_resjacfunc_calib[["text"]]
  Rmodobj$calib$partinfo  = temp_resjacfunc_calib[["partinfo"]]
  Rmodobj$calib$graph     = attr(Rmodobj$calib$partinfo, "graph")
  Rmodobj$calib$layout    = attr(Rmodobj$calib$partinfo, "layout")
  attributes(Rmodobj$calib$partinfo) = NULL
  if (!is.null(temp_resjacfunc_calib[["int_derivs"]])) {
    Rmodobj$integrate = int_merge_derivs(Rmodobj[["integrate"]], temp_resjacfunc_calib[["int_derivs"]], for_cpp = FALSE)
  }

  temp_npart = length(Rmodobj[["calib"]][["partinfo"]])
  if ((temp_npart > 1) && verbose) cli::cli_alert_info("Info: Calibration system was partitioned into {fmtlin(temp_npart)} sequential subsystems.")

  # create hash of user functions and active derivative rules
  myfuncs = Rmodobj[["func"]][["str"]]

  # build Leibniz derivative rules for integral wrappers (if any)
  has_int = !is.null(Rmodobj[["integrate"]]) && length(Rmodobj[["integrate"]][["targets"]]) > 0
  mod_dr  = if (has_int) {
    int_build_drule(Rmodobj[["integrate"]][["targets"]], Rmodobj[["integrate"]][["formals"]],
                    Rmodobj[["integrate"]][["addparamargs"]], full = FALSE)
  } else {
    list("drule" = Deriv::drule, "specs" = list())
  }

  if (!is.null(cache_Deriv)) {
    hashfuncstr = md5(paste0(c(if (is.null(myfuncs)) "" else sortN(myfuncs), hash_drule(mod_dr[["drule"]])), collapse = "\n"))
  }

  # load user functions to memory
  temp_env = new.env()
  assign(".use_interm_terms", Rmodobj[["option"]][["use_interm_terms"]], envir = temp_env)
  if (has_int) {
    assign(".Rmod_drule", mod_dr[["drule"]], envir = temp_env)
    for (s in c(Rmodobj[["integrate"]][["deriv_cpp_str"]], Rmodobj[["integrate"]][["wrapper_str"]])) eval(parse(text = s), temp_env)
  }
  if (length(myfuncs) > 0) for (ii in seq_along(myfuncs)) eval(parse(text = myfuncs[ii]), temp_env)

  Rmodobj$eval$ss_func = genresjacfunc(Rmodobj, "ss", usetempterms = TRUE, use.ad = use.ad, cpp = cpp,
                                       cache_Deriv = cache_Deriv, hashfuncstr = hashfuncstr, envir = temp_env,
                                       drule = mod_dr[["drule"]], int_specs = mod_dr[["specs"]])[["text"]]

  if (verbose) cli::cli_progress_done()

  if (cpp) Rmodobj$eval_cpp$ss_func = attr(Rmodobj[["eval"]][["ss_func"]], "cpp"); attributes(Rmodobj[["eval"]][["ss_func"]]) = NULL

  if (Rmodobj[["model"]][["is_dynamic"]]) {
    temp_func_text = if (use.ad) "dual" else "symbolic" # nolint
    if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Generating dynamic residual-jacobian functions ...",
                                        msg_done = "Dynamic {temp_func_text} residual-jacobian functions generated.")
    temp_dyn_func                = genresjacfunc(Rmodobj, usetempterms = TRUE, use.ad = use.ad, cpp = cpp,
                                                 cache_Deriv = cache_Deriv, hashfuncstr = hashfuncstr, envir = temp_env,
                                                 drule = mod_dr[["drule"]], int_specs = mod_dr[["specs"]])
    Rmodobj$eval$dyn_func        = temp_dyn_func[["text"]]
    Rmodobj$eval$dyn_nzpos       = temp_dyn_func[["nzpos"]]
    Rmodobj$eval$dyn_ind_zero    = temp_dyn_func[["ind_zero"]]

    if (cpp) Rmodobj$eval_cpp$dyn_func = attr(Rmodobj[["eval"]][["dyn_func"]], "cpp"); attributes(Rmodobj[["eval"]][["dyn_func"]]) = NULL

    if (verbose) cli::cli_progress_done()
  }

  if (has_int && !use.ad) {
    mat_mod = int_materialize_derivs(c(Rmodobj[["eval"]][["ss_func"]], Rmodobj[["eval"]][["dyn_func"]]),
                                     mod_dr[["specs"]], temp_env, mod_dr[["drule"]],
                                     cache.exp = Rmodobj[["option"]][["use_interm_terms"]], full = FALSE)
    Rmodobj$integrate = int_merge_derivs(Rmodobj[["integrate"]], mat_mod, for_cpp = TRUE)
  }

  if (cpp) Rmodobj$eval_cpp$initcpp  = geninitcpp(Rmodobj)
  if (cpp) Rmodobj$eval_cpp$userfunc = genuserfunccpp(Rmodobj)

  # store control object
  Rmodobj$Rmodctrl                   = genRmodctrl(Rmodobj)

  if (use_cache) {
    if (verbose) cli::cli_progress_step("{cli::symbol$arrow_right} Updating cache ...",
                                        msg_done = "Cache updated in {cache_file_norm}.",
                                        msg_failed = "Updating cache to {cache_file_norm} failed.")

    parent.env(cache_Deriv) = emptyenv()
    saveRDS(cache_Deriv, file = cache_file)
    if (verbose) cli::cli_progress_done()
  }

  if (verbose) cli::cli_alert_success(cli::col_cyan("{.strong Rmod-object successfully created!}"))

  stop_time = Sys.time()
  if (verbose) cat(sprintf("Elapsed time: %.4f secs.\n\n", difftime(stop_time, start_time, units = "secs")[[1]]))

  class(Rmodobj) = "Rmodobj"

  return(invisible(Rmodobj))
}

#' Apply the Rmod pre-processor to an \link{Rmod} model file
#'
#' @description Run the pre-processor on a model file and return the resulting blocks, without compiling.
#'
#' @inheritParams compileRmod
#'
#' @returns A list with the pre-processed `model`, `func`, and `calib` blocks.
#'
#' @seealso See the corresponding vignette \code{vignette("preproc", package = "Rmod")} for more information on how to work with the pre-processor.
#'
#' @export
preprocRmod = function(filename, envir = parent.frame()) {
  genRmodobj(filename = filename, use_cache = FALSE, envir = envir, verbose = FALSE, preproc_only = TRUE)
}
